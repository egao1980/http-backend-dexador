(in-package #:http-backend-dexador)

;;; Sync http-protocol backend over dexador.
;;; Soft-load content encodings via http-protocol probes.
;;; Bodies are streams/octets only — no filesystem interaction.

(defclass dexador-backend (http-backend)
  ()
  (:default-initargs :name "dexador"))

(defmethod backend-http-versions ((backend dexador-backend))
  "Dexador is HTTP/1.1 only (RFC 9112). Forced :http/2 → http-version-not-available."
  (declare (ignore backend))
  '(:http/1.1))

(defun %soft-load-content-codings ()
  "Soft-load the optional Content-Encoding backends through http-protocol's
   cached probe: CONTENT-CODING-SUPPORTED-P loads a coding's system once and
   caches a miss. A backend is made per facade request (cl-stack-http
   ENSURE-HTTP-BACKEND); an ASDF:LOAD-SYSTEM per coding per call re-planned
   four trees each time and warned about recursive ASDF use inside an
   operation (#26)."
  (dolist (coding '(:gzip :br :zstd :snappy))
    (ignore-errors (content-coding-supported-p coding))))

(defun make-dexador-backend ()
  "Return a DEXADOR-BACKEND. Content encodings are soft-loaded, once per image."
  (%soft-load-content-codings)
  (make-instance 'dexador-backend))

(defvar *dexador-request-fn* nil
  "When non-NIL, called instead of DEX:REQUEST (for tests).
   Same values contract: (values body status headers uri).")

(defparameter *dexador-default-header-names* '("user-agent" "host" "accept" "connection")
  "Headers dexador writes itself when the name is missing from its alist.")

(defun %merge-headers (client-headers request-headers)
  "MERGE-HEADERS (request replaces client by name, NIL removes). A removed
   name dexador would fill in stays as (name . NIL): dexador then sends none.
   On Windows %CALL-DEXADOR turns those into what WinHTTP needs."
  (remove-if (lambda (pair)
               (and (null (cdr pair))
                    (not (member (car pair) *dexador-default-header-names*
                                 :test #'string=))))
             (merge-headers client-headers request-headers :keep-removed t)))

(defun %accept-encoding-header (spec)
  (cond ((null spec) nil)
        ((eq spec :default) (default-accept-encoding :as :string))
        ((eq spec t) (default-accept-encoding :as :string))
        ((stringp spec) spec)
        ((listp spec)
         (format nil "~{~(~A~)~^,~}"
                 (mapcar #'normalize-content-coding spec)))
        (t (string spec))))

(defun %merge-extra-headers (headers extra)
  (let ((h headers))
    (dolist (pair extra h)
      (setf h (acons (car pair) (cdr pair)
                     (remove (car pair) h :key #'car :test #'string-equal))))))

(defun apply-response-content-encoding (body headers &key (decompress t) max-octets max-codings)
  "Decode BODY according to Content-Encoding in HEADERS.
   Stream bodies use WRAP-RESPONSE-BODY-STREAM (Gray CE chain).
   Vector bodies: skip gzip/deflate (dexador already decoded those, under
   its own *MAX-RESPONSE-BODY-OCTETS*); the rest decoded to at most
   MAX-OCTETS octets. More than MAX-CODINGS codings, either way:
   HTTP-RESPONSE-TOO-LARGE. NIL: no limit (#59)."
  (let ((codings (and decompress
                      (parse-content-encoding (gethash "content-encoding" headers)))))
    (when (and max-codings (> (length codings) max-codings))
      (error 'http-response-too-large
             :limit-name :max-content-codings :limit max-codings
             :detail (format nil "~D codings stacked on the body" (length codings))
             :message (format nil "~D codings stacked on the body" (length codings)))))
  (cond
    ((streamp body)
     (wrap-response-body-stream body headers :decompress decompress))
    (t
     (let* ((ce (gethash "content-encoding" headers))
            (codings (parse-content-encoding ce)))
       (cond
         ((or (null decompress) (null codings))
          (values body headers))
         (t
          (let* ((remaining (remove-if (lambda (c) (member c '(:gzip :deflate)))
                                       codings))
                 (decoded (if remaining
                              (decode-content-codings remaining body :max-octets max-octets)
                              body))
                 (ht (let ((n (make-hash-table :test #'equal)))
                       (maphash (lambda (k v) (setf (gethash k n) v)) headers)
                       (remhash "content-encoding" n)
                       (remhash "content-length" n)
                       n)))
            (values decoded ht))))))))

(defvar *total-watchdog* nil
  "Windows, while %CALL-WITH-TIMEOUTS runs an attempt that has a TOTAL: a
   function of one thunk, a dexador call, that runs it in a thread of its own
   and gives up on it when what is left of TOTAL runs out
   (%CALL-WITH-WATCHDOG). %CALL-DEXADOR sends each real dexador call through
   it. NIL otherwise.")

(defparameter +dexador-specials+
  '(dexador:*dexador-backend* dexador:*connection-pool* dexador:*use-connection-pool*
    dexador:*default-connect-timeout* dexador:*default-read-timeout*
    dexador:*default-proxy* dexador:*verbose* dexador:*not-verify-ssl*
    ;; the WinHTTP session agent when no User-Agent is given (#50)
    dexador.util:*default-user-agent*
    ;; the client's response size limits (#59)
    dexador:*max-response-header-octets* dexador:*max-response-body-octets*)
  "dexador's specials. A dexador call made in another thread gets them bound
   as they are in the thread that made it: a new thread sees global values
   only.")

(defun %call-with-watchdog (seconds thunk on-timeout)
  "Call THUNK in a thread of its own and wait for it at most SECONDS.
   → THUNK's values; a serious condition it signals is signalled again in
   this thread. When SECONDS run out first, or are not positive, → the
   values of ON-TIMEOUT, called in this thread, and THUNK is left to end on
   its own: whatever it returns or signals then is dropped.

   This is how TOTAL holds on Windows (#29). dexador runs over WinHTTP
   there, in blocking calls that no SBCL deadline reaches, on a request
   handle dexador keeps to itself; WinHTTP's documentation also rules out
   closing a synchronous request's handle from another thread. WinHTTP's own
   timeouts bound one phase each and are checked late: on windows-latest a
   1 s receive timeout ended a call to a silent server after 1.3 s to more
   than 4 s."
  (if (not (plusp seconds))
      (funcall on-timeout)
      (let ((done (bt:make-semaphore :name "http-backend-dexador call"))
            (outcome nil))
        (bt:make-thread
         (lambda ()
           (setf outcome
                 (handler-case (cons :values (multiple-value-list (funcall thunk)))
                   (serious-condition (c) (cons :condition c))))
           (bt:signal-semaphore done))
         :name "http-backend-dexador call")
        (cond ((not (bt:wait-on-semaphore done :timeout seconds))
               (funcall on-timeout))
              ((eq :condition (car outcome))
               (error (cdr outcome)))
              (t
               (values-list (cdr outcome)))))))

(defun %detached-dexador-call (function url args)
  "A thunk that applies FUNCTION (DEXADOR:REQUEST) to URL and ARGS, made to
   run in another thread for a call SEND may give up on. dexador's specials
   are bound there to their values here (+DEXADOR-SPECIALS+), and the
   :COOKIE-JAR is a copy: dexador reads and merges the jar destructively
   (cl-cookie), so a call still running after a timeout must not share the
   caller's jar. Nothing is lost: SEND merges each response's cookies into
   the caller's jar itself (MERGE-RESPONSE-COOKIES)."
  (let ((jar (getf args :cookie-jar))
        (bound (mapcar #'symbol-value +dexador-specials+)))
    (when jar
      (setf args (copy-list args)
            (getf args :cookie-jar)
            (cl-cookie:make-cookie-jar
             :cookies (copy-list (cl-cookie:cookie-jar-cookies jar)))))
    (lambda ()
      (progv +dexador-specials+ bound
        (apply function url args)))))

(defun %removed-default-header-p (pair)
  "True for a (name . NIL) PAIR of a header dexador adds itself."
  (and (null (cdr pair))
       (member (car pair) *dexador-default-header-names* :test #'string-equal)))

(defun %call-dexador (url &rest args &key proxy headers &allow-other-keys)
  "One dexador request: *DEXADOR-REQUEST-FN* (tests), else DEXADOR:REQUEST.
   On Windows a proxy is refused (#23), and a call under a TOTAL goes
   through *TOTAL-WATCHDOG* in a thread of its own (%DETACHED-DEXADOR-CALL).
   On Windows dexador's WinHTTP backend writes a NIL header value as \"NIL\"
   and takes its session agent from User-Agent: a removed User-Agent / Host /
   Accept / Connection is dropped, and a removed User-Agent is an empty
   agent (#50). A NIL Content-Type stays (dexador sends none for it)."
  (declare (ignorable proxy headers))
  #+(and (or windows win32) (not miser))
  (when (some #'%removed-default-header-p headers)
    (let ((ua (assoc "user-agent" headers :test #'string-equal))
          (args (copy-list args)))
      (setf (getf args :headers)
            (remove-if #'%removed-default-header-p headers))
      (return-from %call-dexador
        (if (and ua (null (cdr ua)))
            (let ((dexador.util:*default-user-agent* ""))
              (apply #'%call-dexador url args))
            (apply #'%call-dexador url args)))))
  (cond
    (*dexador-request-fn*
     (apply *dexador-request-fn* url args))
    #+(and (or windows win32) (not miser))
    (proxy
     ;; dexador 0.9.16's WinHTTP backend ignores :proxy and opens its session
     ;; with WINHTTP_ACCESS_TYPE_NO_PROXY: going direct would bypass the proxy
     ;; the caller (or the system) configured (#23).
     (error 'unsupported-operation
            :operation :proxy
            :message (format nil "http-backend-dexador: dexador's WinHTTP backend cannot use a proxy (~A); use http-backend-winhttp or http-backend-async" proxy)))
    #+(and (or windows win32) (not miser))
    (*total-watchdog*
     (funcall *total-watchdog* (%detached-dexador-call #'dexador:request url args)))
    (t
     (apply #'dexador:request url args))))

;;; Internals (#57). On Windows dexador runs over winhttp, whose WIN-ERROR
;;; condition is not exported. That is the only third-party internal this
;;; backend uses; it is listed here and checked at load on Windows. TLS
;;; conditions come from cl-stack-ssl, dexador's from DEXADOR.ERROR.

(defparameter +internals+
  '(("WINHTTP" "WIN-ERROR" :class)
    ("WINHTTP" "WIN-ERROR-CODE" :function))
  "(package name kind) of each third-party internal this backend uses (winhttp
   0.1.0, Windows only).")

(defun %internal (package name)
  "The +INTERNALS+ symbol NAME of PACKAGE, or NIL when PACKAGE is not loaded."
  (let ((pkg (find-package package)))
    (and pkg (find-symbol name pkg))))

(defun %missing-internals ()
  "The +INTERNALS+ entries the loaded libraries lack."
  (remove-if (lambda (entry)
               (destructuring-bind (package name kind) entry
                 (let ((symbol (%internal package name)))
                   (and symbol
                        (ecase kind
                          (:function (fboundp symbol))
                          (:class (find-class symbol nil)))))))
             +internals+))

#+(and (or windows win32) (not miser))
(let ((missing (%missing-internals)))
  (when missing
    (cerror "Load the backend anyway."
            "http-backend-dexador: this winhttp lacks ~{~{~A::~A~*~}~^, ~} (tested with winhttp 0.1.0); WinHTTP errors would not map to http-protocol conditions"
            missing)))

(defun %winhttp-timeout-p (condition)
  "True for the winhttp WIN-ERROR with ERROR_WINHTTP_TIMEOUT (12002): on
   Windows dexador runs over WinHTTP, whose receive timeout ends in that."
  (eql 12002 (%winhttp-error-code condition)))

(defun %timeout-error-p (condition)
  "Dexador/usocket/OS/WinHTTP timeout types are not a single CLOS class."
  (let ((type (type-of condition)))
    (or (typep condition 'http-timeout-error)
        (and (symbolp type)
             (search "TIMEOUT" (symbol-name type) :test #'char-equal))
        (%winhttp-timeout-p condition))))

(defun %condition-text (condition)
  "CONDITION's report, or its type when the report itself fails."
  (or (ignore-errors (princ-to-string condition))
      (princ-to-string (type-of condition))))

(defun %winhttp-error-code (condition)
  "The code of a winhttp WIN-ERROR, or NIL for any other condition."
  (let ((type (%internal "WINHTTP" "WIN-ERROR"))
        (code (%internal "WINHTTP" "WIN-ERROR-CODE")))
    (and type code (find-class type nil) (typep condition type) (fboundp code)
         (funcall code condition))))

(defparameter +winhttp-tls-codes+
  '(12037 12038 12044 12045 12057 12169 12175 12179)
  "WinHTTP errors about the TLS session or the server certificate: cert date
   and CN invalid, client cert needed, invalid CA, revocation, invalid cert,
   secure failure, cert wrong usage.")

(defun %proxy-refusal-p (condition)
  "True when CONDITION, a dexador HTTP-REQUEST-FAILED, is the proxy's answer
   rather than the origin's: a refused CONNECT (HTTP-PROXY-CONNECT-FAILED,
   dexador 0.9.16.3, #30) or a failed SOCKS5 connect."
  (typep condition '(or dexador.error:http-proxy-connect-failed
                     dexador.error:socks5-proxy-request-failed)))

(defun %transport-condition (condition)
  "The http-protocol condition for CONDITION, a failure dexador, usocket,
   cl+ssl, WinHTTP or the socket stream let through (#22, #31), or NIL to
   leave it as it is. A TLS failure (cl+ssl's, other than a socket failure
   seen through its Lisp BIO, or WinHTTP's) → HTTP-TLS-ERROR; a socket,
   resolver or stream failure → HTTP-CONNECTION-ERROR. The message keeps the
   original report (for TLS the OpenSSL reason, such as \"certificate verify
   failed\"). http-protocol conditions and timeouts are not touched."
  (flet ((make (type)
           (make-condition type
                           :message (format nil "dexador: ~A: ~A"
                                            (type-of condition)
                                            (%condition-text condition)))))
    (cond ((typep condition 'http-error) nil)
          ((typep condition 'dexador:response-too-large)
           ;; dexador 0.9.16.7: over a limit SEND bound from the client (#59).
           (make-condition 'http-response-too-large
                           :limit-name (ecase (dexador:response-too-large-limit-name condition)
                                         (:header :max-response-header-octets)
                                         (:body :max-response-body-octets))
                           :limit (dexador:response-too-large-limit condition)
                           :detail (%condition-text condition)
                           :message (format nil "dexador: ~A" (%condition-text condition))))
          ((%timeout-error-p condition) nil)
          #-(and (or windows win32) (not miser))
          ((%lisp-bio-failure-p condition) (make 'http-connection-error))
          #-(and (or windows win32) (not miser))
          ((typep condition 'cl-stack-ssl:cl+ssl-error) (make 'http-tls-error))
          ((let ((code (%winhttp-error-code condition)))
             (and code (member code +winhttp-tls-codes+)))
           (make 'http-tls-error))
          ((%winhttp-error-code condition) (make 'http-connection-error))
          ((typep condition 'end-of-file)
           ;; dexador 0.9.16.3: the connection ended before the response head;
           ;; 0.9.16.6: before the end of the body (#58).
           (make-condition 'http-incomplete-response
                           :message (format nil "dexador: connection closed before the end of the response: ~A"
                                            (%condition-text condition))))
          ((or (typep condition 'usocket:socket-error)
               (typep condition 'usocket:ns-error)
               (typep condition 'stream-error)
               #+sbcl (typep condition 'sb-bsd-sockets:socket-error))
           (make 'http-connection-error))
          (t nil))))

(defun %dexador-seconds (seconds)
  "Whole seconds for dexador (>= 1 when a deadline is set).
   usocket's :receive-timeout on SBCL/Windows multiplies by 1000 and binds a
   (signed-byte 32) alien, so 30.0 → 30000.0 type-errors and every request
   dies; integers are what dexador's own defaults use."
  (and seconds (max 1 (ceiling seconds))))

(defun %dexador-read-seconds (seconds)
  "dexador's :read-timeout for SECONDS. On SBCL off Windows, usocket makes it
   the socket fd-stream's timeout, a float, so it stays exact (:read 1.5 waits
   1.5 s, not 2). On Windows dexador 0.9.16.5 keeps it as a deadline on each
   WinHTTP read, a float too (#41). Other Lisps differ: whole seconds there
   (%DEXADOR-SECONDS)."
  #+(or sbcl (and (or windows win32) (not miser)))
  (and seconds (float (if (plusp seconds) seconds 1) 1.0))
  #-(or sbcl (and (or windows win32) (not miser)))
  (%dexador-seconds seconds))

(defun %dexador-timeouts (request client)
  "Map protocol HTTP-TIMEOUT onto dexador. → (values CONNECT READ TOTAL EXPLICIT-READ)

   CONNECT / READ: seconds for dexador's :connect-timeout / :read-timeout
   (each falls back to TOTAL, then 10 s, and neither exceeds TOTAL). On
   Windows dexador 0.9.16.5 keeps READ as a deadline on each WinHTTP read
   (#41), and both also end a call SEND gave up on at TOTAL
   (%CALL-WITH-WATCHDOG). CONNECT is in whole seconds; READ is exact on SBCL
   and on Windows (see %DEXADOR-READ-SECONDS). Previously only
   NUMBER timeouts were forwarded, so plist/HTTP-TIMEOUT/NIL meant no
   deadline and SEND could hang (keep-alive reuse, fat PDFs).
   TOTAL: seconds the backend caps the whole attempt at (#24), or NIL.
   EXPLICIT-READ: the caller's READ phase in seconds when TOTAL does not
   already bound it (no TOTAL, or a longer one), else NIL."
  (let* ((timeout (effective-timeout request client))
         (read (timeout-read timeout))
         (total (timeout-total timeout))
         (total (and total (plusp total) total)))
    (flet ((cap (seconds)
             (if total (min seconds total) seconds)))
      (values (%dexador-seconds (cap (timeout-connect-seconds timeout)))
              (%dexador-read-seconds (cap (timeout-read-seconds timeout)))
              total
              (and read (plusp read) (or (null total) (< read total)) read)))))

(defun %https-url-p (url)
  (string-equal "https" (quri:uri-scheme (quri:uri url))))

(defun %lisp-bio-failure-p (condition)
  "True for the ssl-error cl+ssl's Lisp BIO reports when a read or write on
   the socket stream failed, a timeout included: the BIO catches the Lisp
   condition and leaves only its own source file in the OpenSSL error queue.
   Never on Windows, where dexador runs over WinHTTP, not cl+ssl."
  #+(and (or windows win32) (not miser)) (declare (ignore condition))
  #+(and (or windows win32) (not miser)) nil
  #-(and (or windows win32) (not miser))
  (and (typep condition 'cl-stack-ssl:cl+ssl-error)
       (search "bio.lisp" (ignore-errors (princ-to-string condition)))
       t))

(defun %call-with-deadline (seconds thunk)
  "Call THUNK under an SBCL deadline of SECONDS (NIL: no deadline). Every
   blocking socket wait checks it: plain fd-streams, cl+ssl's socket BIO and
   connect. Elsewhere THUNK runs without one."
  #+sbcl
  (if seconds
      (sb-sys:with-deadline (:seconds seconds) (funcall thunk))
      (funcall thunk))
  #-sbcl
  (progn seconds (funcall thunk)))

(defun %needs-lisp-bio-p (url explicit-read &optional want-stream max-redirects)
  "True for a request whose TLS reads must see the connection's read
   timeout: one with its own read phase (see %CALL-WITH-TIMEOUTS), and a
   streamed one (WANT-STREAM). A streamed body is read after SEND returns,
   outside the TOTAL deadline, so only the read timeout ends a stalled body,
   as it does on plain HTTP. TLS is opened for an https:// URL and, when
   redirects are followed (MAX-REDIRECTS > 0), for an http:// URL too: its
   redirect to https:// is read over the same BIO (#24). Never on Windows:
   dexador runs over WinHTTP there, whose receive timeout holds for HTTPS
   too."
  #+(and (or windows win32) (not miser)) (declare (ignore url explicit-read want-stream max-redirects))
  #+(and (or windows win32) (not miser)) nil
  #-(and (or windows win32) (not miser))
  (and (or explicit-read want-stream)
       (or (%https-url-p url)
           (and max-redirects (plusp max-redirects)))
       t))

(defvar *max-connection-pools* 8
  "Pools kept at once. Making one more closes the idle connections of the
   least recently used.")

(defvar *connection-pools* '()
  "((key . dexador pool) ...), most recently used first.")

(defvar *connection-pools-lock* (bt:make-lock "http-backend-dexador pools"))

(defun %pool-key (url read-seconds lisp-bio proxy verify)
  "Requests whose connections behave alike share a pool. Plain HTTP: by the
   fd-stream read timeout. HTTPS over cl+ssl's socket BIO: all together, since
   that BIO never sees the read timeout (the deadline bounds those requests).
   HTTPS over the Lisp BIO: by read timeout. PROXY is part of the key, as
   dexador's own key leaves it out and would hand a proxied connection to a
   direct request for the same origin. So is VERIFY (dexador's :insecure is
   NOT VERIFY): the certificate is checked only when a connection is opened,
   and the pools are the backend's, shared by every client, so a :verify nil
   client's connection must never serve a client that verifies. Plain HTTP
   keeps it too, for the TLS connections a redirect to https:// opens; for
   the same reason plain HTTP is keyed by LISP-BIO, so a socket-BIO TLS
   connection a redirect opened never serves a request that needs the read
   timeout (#24)."
  (list (cond ((not (%https-url-p url)) (if lisp-bio :http-lisp-bio :http))
              (lisp-bio :https-lisp-bio)
              (t :https))
        (and (or lisp-bio (not (%https-url-p url))) read-seconds)
        (if verify :verify :insecure)
        proxy))

(defun %connection-pool (key)
  "The dexador connection pool for KEY, made on first use."
  (let ((evicted nil) (pool nil))
    (bt:with-lock-held (*connection-pools-lock*)
      (let ((entry (assoc key *connection-pools* :test #'equal)))
        (if entry
            (setf *connection-pools*
                  (cons entry (delete entry *connection-pools* :test #'eq)))
            (progn
              (setf entry (cons key (dexador:make-connection-pool)))
              (push entry *connection-pools*)
              (when (> (length *connection-pools*) *max-connection-pools*)
                (setf evicted (car (last *connection-pools*))
                      *connection-pools* (butlast *connection-pools*)))))
        (setf pool (cdr entry))))
    (when evicted
      (let ((dexador:*connection-pool* (cdr evicted)))
        (ignore-errors (dexador:clear-connection-pool))))
    pool))

(defun clear-connection-pools ()
  "Close every idle connection the backend keeps, in all of its pools."
  (let ((pools (bt:with-lock-held (*connection-pools-lock*)
                 (shiftf *connection-pools* '()))))
    (dolist (entry pools)
      (let ((dexador:*connection-pool* (cdr entry)))
        (ignore-errors (dexador:clear-connection-pool))))
    (values)))

(defun %idempotent-method-p (method)
  "RFC 9110 §9.2.2: GET HEAD OPTIONS TRACE PUT DELETE."
  (member method '(:get :head :options :trace :put :delete) :test #'string-equal))

(defun %origin-key (url)
  "dexador's pool key for URL: scheme://authority."
  (let ((uri (quri:uri url)))
    (format nil "~A://~A" (quri:uri-scheme uri) (quri:uri-authority uri))))

(defun %call-with-connection-pool (pool url take-pooled thunk)
  "Call THUNK (one dexador call) with POOL as dexador's connection pool.
   TAKE-POOLED NIL (a non-idempotent method): THUNK starts from an empty pool,
   so dexador opens a fresh connection, and the connection it keeps goes
   into POOL afterwards. dexador resends a request once when a reused
   connection fails (since 0.9.16.3 not after a read timeout), with no
   method check; a request
   that never starts on a reused connection is never resent (RFC 9110
   §9.2.2)."
  (if take-pooled
      (let ((dexador:*connection-pool* pool))
        (funcall thunk))
      (let ((staging (dexador:make-connection-pool))
            (origin (%origin-key url)))
        (unwind-protect
            (let ((dexador:*connection-pool* staging))
              (funcall thunk))
          (loop for stream = (let ((dexador:*connection-pool* staging))
                               (dexador.connection-cache:steal-connection origin))
                while stream
                do (let ((dexador:*connection-pool* pool))
                     (dexador.connection-cache:push-connection origin stream #'close)))
          (let ((dexador:*connection-pool* staging))
            (ignore-errors (dexador:clear-connection-pool)))))))

(defclass dexador-body-stream (trivial-gray-streams:fundamental-binary-input-stream)
  ((source :initarg :source :reader body-stream-source
           :documentation "dexador's body stream (binary).")
   (pool :initarg :pool :reader body-stream-pool
         :documentation "The backend pool the connection came from.")
   (read-seconds :initarg :read-seconds :initform nil
                 :reader body-stream-read-seconds
                 :documentation "The connection's read timeout, in seconds.")
   (lisp-bio :initarg :lisp-bio :initform nil :reader body-stream-lisp-bio-p
             :documentation "True when the connection reads TLS through cl+ssl's Lisp BIO.")
   (expected :initarg :expected :initform nil :reader body-stream-expected
             :documentation "The octets Content-Length promises, or NIL (no length, or a coded body).")
   (seen :initform 0 :accessor body-stream-seen
         :documentation "Octets read so far.")
   (eof :initform nil :accessor body-stream-eof-p))
  (:documentation "A streamed response body over dexador's. Each read and the
   close run with the backend pool as dexador's connection pool: dexador puts
   a kept-alive connection back into DEXADOR:*CONNECTION-POOL* when its body
   ends or is closed, and SEND's binding is gone by then, so the connection
   went to dexador's global pool and was never reused. Closed before the
   end, the connection is closed instead: dexador would pool it with unread
   body octets still on the wire. A read that outlasts the connection's read
   timeout signals HTTP-TIMEOUT-ERROR, as SEND does. TOTAL bounds SEND (the
   status line and headers), not the reads after it, which the read timeout
   bounds while the body keeps arriving (urllib3 and httpx stream the same
   way; so does http-backend-async). An end of file before EXPECTED octets
   signals HTTP-INCOMPLETE-RESPONSE (#58)."))

(defun %elapsed-seconds (start)
  (/ (- (get-internal-real-time) start)
     (float internal-time-units-per-second 1d0)))

(defun %call-body-io (stream thunk &optional (pool (body-stream-pool stream)))
  "Call THUNK, one read or the close of STREAM's source, with POOL as
   dexador's connection pool, mapping a timeout to HTTP-TIMEOUT-ERROR: an
   OS or usocket timeout (plain HTTP), and a Lisp-BIO failure after the read
   timeout (HTTPS; the BIO reports the fd-stream timeout as a generic
   ssl-error, see %CALL-WITH-TIMEOUTS). Other transport failures map as in
   SEND (%TRANSPORT-CONDITION): a body that ends early is
   HTTP-INCOMPLETE-RESPONSE (#58)."
  (let ((dexador:*connection-pool* pool)
        (start (get-internal-real-time))
        (read (body-stream-read-seconds stream)))
    (handler-bind
        ((error
           (lambda (c)
             (cond ((typep c 'http-error) nil)
                   ((%timeout-error-p c)
                    (error 'http-timeout-error
                           :message (format nil "dexador: read timeout on the response body (~A)" c)))
                   ((and read
                         (body-stream-lisp-bio-p stream)
                         (%lisp-bio-failure-p c)
                         (>= (%elapsed-seconds start) (* 0.95 read)))
                    (error 'http-timeout-error
                           :message (format nil "dexador: read timeout after ~,1F s on the response body" read)))
                   (t
                    (let ((mapped (%transport-condition c)))
                      (when mapped
                        (error mapped))))))))
      (funcall thunk))))

(defmethod stream-element-type ((stream dexador-body-stream))
  '(unsigned-byte 8))

(defun %check-body-end (stream)
  "At the end of STREAM's source: signal HTTP-INCOMPLETE-RESPONSE when fewer
   octets came than Content-Length promised."
  (let ((expected (body-stream-expected stream))
        (seen (body-stream-seen stream)))
    (when (and expected (< seen expected))
      (error 'http-incomplete-response
             :message (format nil "dexador: the body ended after ~D of ~D octets"
                              seen expected)))))

(defmethod trivial-gray-streams:stream-read-byte ((stream dexador-body-stream))
  (let ((byte (%call-body-io stream
                             (lambda () (read-byte (body-stream-source stream) nil :eof)))))
    (cond ((eq byte :eof)
           (setf (body-stream-eof-p stream) t)
           (%check-body-end stream))
          (t (incf (body-stream-seen stream))))
    byte))

(defmethod trivial-gray-streams:stream-read-sequence
    ((stream dexador-body-stream) sequence start end &key)
  (let* ((end (or end (length sequence)))
         (pos (%call-body-io stream
                             (lambda ()
                               (read-sequence sequence (body-stream-source stream)
                                              :start start :end end)))))
    (incf (body-stream-seen stream) (- pos start))
    (when (< pos end)
      (setf (body-stream-eof-p stream) t)
      (%check-body-end stream))
    pos))

;;; LISTEN on dexador's body streams (#43, #45). dexador 0.9.16.2
;;; (egao1980/dexador fork) gives its keep-alive body streams a
;;; STREAM-LISTEN that never blocks; chunked bodies are always one of them.

(defun %gray-listen-p (stream)
  "True unless STREAM is a Gray stream with no STREAM-LISTEN method."
  (or (not (typep stream 'trivial-gray-streams:fundamental-stream))
      (and (compute-applicable-methods #'trivial-gray-streams:stream-listen
                                       (list stream))
           t)))

(defun %source-listen (source)
  "CL:LISTEN on SOURCE, dexador's body stream. NIL for a stream with no
   STREAM-LISTEN (a dexador older than 0.9.16.2) instead of an error."
  (and (%gray-listen-p source)
       (open-stream-p source)
       (listen source)
       t))

(defmethod trivial-gray-streams:stream-listen ((stream dexador-body-stream))
  (and (not (body-stream-eof-p stream))
       (open-stream-p stream)
       (%call-body-io stream (lambda () (%source-listen (body-stream-source stream))))))

(defmethod close ((stream dexador-body-stream) &key abort)
  (when (open-stream-p stream)
    (if (body-stream-eof-p stream)
        (%call-body-io stream (lambda () (close (body-stream-source stream) :abort abort)))
        ;; Not read to the end: let dexador pool the connection in a pool of
        ;; its own, then close that pool's connections.
        (let ((discard (dexador:make-connection-pool)))
          (unwind-protect
              (%call-body-io stream
                             (lambda () (close (body-stream-source stream) :abort abort))
                             discard)
            (let ((dexador:*connection-pool* discard))
              (dexador:clear-connection-pool))))))
  (call-next-method))

(defun %wrap-streamed-body (body pool read-seconds lisp-bio &optional expected)
  "BODY as a DEXADOR-BODY-STREAM when it is a stream (:want-stream t), else
   BODY. EXPECTED: the octets Content-Length promises (see %EXPECTED-BODY-OCTETS)."
  (if (and (streamp body) (not (typep body 'dexador-body-stream)))
      (make-instance 'dexador-body-stream
                     :source body :pool pool
                     :read-seconds read-seconds :lisp-bio lisp-bio
                     :expected expected)
      body))

(defun %expected-body-octets (method status headers)
  "The octets of body Content-Length promises for a STATUS answer to METHOD
   with response HEADERS, or NIL when there is no body, no plain length, or
   a Content-Encoding (the body may be decoded by then)."
  (let ((length (gethash "content-length" headers))
        (coding (gethash "content-encoding" headers)))
    (unless (or (string-equal (string method) "HEAD")
                (< status 200) (= status 204) (= status 304)
                (gethash "transfer-encoding" headers)
                (and coding (string-not-equal (string-trim " " coding) "identity")))
      (let ((n (typecase length
                 (integer length)
                 (string (parse-integer length :junk-allowed t)))))
        (and n (>= n 0) n)))))

(defun %checked-body (body method status headers pool read-seconds lisp-bio)
  "BODY as dexador returned it, checked against Content-Length (#58): an
   octet vector shorter than the length signals HTTP-INCOMPLETE-RESPONSE (on
   Windows WinHTTP returns a body cut short as it came); a stream becomes a
   DEXADOR-BODY-STREAM that signals it at the early end."
  (let ((expected (%expected-body-octets method status headers)))
    (typecase body
      (stream (%wrap-streamed-body body pool read-seconds lisp-bio expected))
      ((vector (unsigned-byte 8))
       (when (and expected (< (length body) expected))
         (error 'http-incomplete-response
                :message (format nil "dexador: the body ended after ~D of ~D octets"
                                 (length body) expected)))
       body)
      (t body))))

(defun %call-with-timeouts (thunk &key total read lisp-bio)
  "Run THUNK (one attempt: a request and the redirects it follows) under the
   protocol timeouts dexador does not enforce itself (#24, #29), signalling
   HTTP-TIMEOUT-ERROR.

   TOTAL caps the attempt. Off Windows (SBCL) that is a deadline, which
   every socket wait checks. On Windows dexador runs over WinHTTP, whose
   blocking calls no deadline reaches: each dexador call goes through
   *TOTAL-WATCHDOG*, so SEND waits for it no longer than what is left of
   TOTAL (%CALL-WITH-WATCHDOG). READ (an explicit read phase TOTAL does not
   cover) matters for HTTPS only: dexador puts its :read-timeout on the
   socket's fd-stream, but cl+ssl's default socket BIO reads the raw
   descriptor, so the timeout never fired. LISP-BIO (set for those requests)
   makes cl+ssl read through the fd-stream, so silence longer than READ ends
   the read as it does for plain HTTP. The BIO reports that as a generic
   ssl-error; one that comes after READ (or TOTAL) seconds is the timeout."
  (let ((start (get-internal-real-time)))
    (flet ((elapsed ()
             (/ (- (get-internal-real-time) start)
                (float internal-time-units-per-second 1d0)))
           (timeout (phase seconds)
             (error 'http-timeout-error
                    :message (format nil "dexador: ~A timeout after ~,1F s"
                                     phase seconds))))
      (handler-bind
          ((error
            (lambda (c)
              (when (and lisp-bio (%lisp-bio-failure-p c))
                (let ((secs (elapsed)))
                  (cond ((and total (>= secs (* 0.95 total)))
                         (timeout "total" total))
                        ((and read (>= secs (* 0.95 read)))
                         (timeout "read" read))))))))
        (handler-case
            #-(and (or windows win32) (not miser))
          (let ((cl+ssl:*default-unwrap-stream-p*
                 (if lisp-bio nil cl+ssl:*default-unwrap-stream-p*)))
            (%call-with-deadline total thunk))
          #+(and (or windows win32) (not miser))
          (let ((*total-watchdog*
                 (and total
                      (lambda (call)
                        (%call-with-watchdog (- total (elapsed)) call
                                             (lambda () (timeout "total" total)))))))
            (%call-with-deadline total thunk))
          #+sbcl
          (sb-sys:deadline-timeout ()
            (timeout "total" total)))))))

(defvar *dexador-absolute-form*
  (let ((system (asdf:find-system "dexador" nil)))
    (and system (asdf:version-satisfies system "0.9.16.1") t))
  "True when the loaded dexador sends a plain-HTTP request to an HTTP proxy in
   absolute-form (RFC 9112 §3.2.2): 0.9.16.1 and later, published from the
   egao1980/dexador fork. 0.9.16 sent the origin-form, which forward proxies
   such as squid answer with 400. An older one is refused for those requests
   (unsupported-operation) instead of failing at the proxy. It still turns
   up: an image that runs the cl-repository client loads the client's own
   dexador 0.9.16 (cl-repository#172), and the .asd cannot require 0.9.16.1
   yet (cl-repository#171).")

(defun %dexador-proxy (request client url)
  "The proxy URL dexador gets for URL, or NIL for a direct connection (#23).
   The protocol proxy (request :proxy over the client's, else the system
   default) is an HTTP-PROXY-CONFIG; dexador takes a URL string. See
   %DEXADOR-PROXY-URL for what goes through and what is refused."
  (%dexador-proxy-url (resolve-proxy (effective-proxy-config request client) url)
                      url))

(defun %dexador-proxy-url (proxy url)
  "The proxy URL dexador gets for PROXY (a resolved proxy URL, or NIL) and
   URL. SOCKS goes out as socks5:// (dexador's SOCKS5 sends the host name,
   no auth). A plain-HTTP URL through an HTTP proxy needs
   *DEXADOR-ABSOLUTE-FORM*.

   An https:// proxy (PROXY-KIND :HTTPS) signals PROXY-TLS-UNSUPPORTED before
   any connection is opened (#53). dexador 0.9.16.1 cannot speak TLS to a
   proxy: its connection code dials every proxy in plain TCP, so the request
   line and Proxy-Authorization would go out in cleartext. Handing dexador a
   TLS stream to the proxy is no way round it: on a failed request dexador
   dials a new connection itself, in plain TCP to the proxy (http://) or
   straight to the origin (https://). USE-VALUE takes another proxy URL, or
   NIL for a direct connection; it is checked like this one."
  (when proxy
    (let ((proxy (if (stringp proxy) proxy (princ-to-string proxy))))
      (case (proxy-kind proxy)
        (:https
         (restart-case
             (error 'proxy-tls-unsupported
                    :proxy (redact-proxy-url proxy)
                    :backend "http-backend-dexador"
                    :message "dexador dials every proxy in plain TCP; use http-backend-async, which speaks TLS to the proxy")
           (use-value (other)
             :report "Use another proxy URL (NIL: connect directly)."
             :interactive (lambda ()
                            (format *query-io* "Proxy URL (empty: direct): ")
                            (force-output *query-io*)
                            (let ((line (string-trim " " (read-line *query-io*))))
                              (list (if (string= line "") nil line))))
             (%dexador-proxy-url other url))))
        (:socks5
         (let ((u (quri:uri proxy)))
           (when (quri:uri-userinfo u)
             (error 'unsupported-operation
                    :operation :socks5-auth
                    :message "http-backend-dexador: dexador's SOCKS5 has no authentication; use http-backend-async"))
           (quri:render-uri
            (quri:make-uri :scheme "socks5"
                           :host (quri:uri-host u)
                           :port (quri:uri-port u)))))
        (:socks4
         (error 'unsupported-operation
                :operation :socks4-proxy
                :message (format nil "http-backend-dexador: dexador has no SOCKS4 (~A); use http-backend-async"
                                 (redact-proxy-url proxy))))
        (t
         (when (and (not *dexador-absolute-form*)
                    (null *dexador-request-fn*)
                    (not (%https-url-p url)))
           (error 'unsupported-operation
                  :operation :http-proxy-origin-form
                  :message (format nil "http-backend-dexador: this dexador (older than 0.9.16.1) would send ~A to the proxy ~A in origin-form, which forward proxies reject; update dexador, or use http-backend-async"
                                   url (redact-proxy-url proxy))))
         proxy)))))

(defun %request-body (request)
  "PREPARE-REQUEST-BODY for dexador, which has no stream writer.
   → (values content extra-headers content-length)
   http-protocol makes two kinds of body a stream itself: multipart (:files)
   and a content coding (:content-encoding). Those are read into octets
   here, as Requests builds a body in memory; SEND refused them before. A
   stream the caller passes as :content stays a stream, which SEND refuses."
  (multiple-value-bind (content extra-headers content-length)
      (prepare-request-body request)
    (let ((given (http-request-content request)))
      (if (and (streamp content)
               (or (http-request-files request)
                   (not (or (streamp given)
                            (and (http-file-p given)
                                 (streamp (http-file-content given)))))))
          (let ((octets (with-open-stream (s content) (slurp-octets s))))
            (values octets extra-headers (length octets)))
          (values content extra-headers content-length)))))

(defun %utf-8-text (octets)
  "The string whose UTF-8 encoding is OCTETS, or NIL when OCTETS are not
   UTF-8 text (a gzip-coded body, say)."
  (let ((text (handler-case (babel:octets-to-string octets :encoding :utf-8)
                (babel:character-decoding-error () nil))))
    (and text
         (equalp octets (babel:string-to-octets text :encoding :utf-8))
         text)))

(defvar *dexador-nil-content-type*
  (let ((system (asdf:find-system "dexador" nil)))
    (and system (asdf:version-satisfies system "0.9.16.3") t))
  "True when the loaded dexador's WinHTTP backend sends no Content-Type for a
   header with a NIL value (0.9.16.3, #35). An older one signals on it.")

(defun %dexador-content (content headers)
  "CONTENT and HEADERS as dexador must get them to send CONTENT as it is
   (#32), and a Content-Type with no CONTENT (#36). → (values content headers)

   Dexador's usocket backend encodes a body itself when the Content-Type it
   is given says so (its first content-type header, compared
   case-sensitively): exactly application/x-www-form-urlencoded makes it
   url-encode a body that is not a string, taking it for an alist, and a
   multipart/ type makes it write the parts of an alist under a boundary of
   its own. http-protocol hands over encoded octets, and both failed. An
   urlencoded body goes as the string it encodes: dexador takes a string as
   already encoded and writes it as UTF-8, which gives back the octets. Any
   other body those checks would catch (multipart, or an urlencoded body
   that is not UTF-8 text) keeps its octets, and its Content-Type value gets
   a leading space. That is optional whitespace before a field value (RFC
   9112 §5), which the recipient strips, and dexador's checks no longer
   match. With a NIL body dexador writes only Content-Length: 0 and skips
   the caller's Content-Type, so a request with a Content-Type and no body
   (S3's CreateMultipartUpload, whose signature covers the header) goes as
   an empty octet body: dexador then writes the header and Content-Length:
   0. A body with no Content-Type gets a NIL-valued one, so dexador writes
   none (#35); on Windows too, where dexador's WinHTTP backend otherwise
   sends octets and headers as they are."
  #+(and (or windows win32) (not miser))
  (values content
          (if (and content
                   *dexador-nil-content-type*
                   (typep content '(or string vector))
                   (null (assoc "content-type" headers :test #'string-equal)))
              ;; dexador 0.9.16.3 sends no Content-Type for a NIL value (#35);
              ;; without one it adds application/octet-stream.
              (append headers (list (cons "content-type" nil)))
              headers))
  #-(and (or windows win32) (not miser))
  (let* ((entry (assoc "content-type" headers :test #'string-equal))
         (type (cdr entry))
         (content (if (and (null content) (stringp type))
                      (make-array 0 :element-type '(unsigned-byte 8))
                      content))
         (octets (and (typep content '(vector (unsigned-byte 8))) (stringp type)))
         (urlencoded (and octets (string= type "application/x-www-form-urlencoded")))
         (multipart (and octets
                         (>= (length type) 10)
                         (string= type "multipart/" :end1 10)))
         (text (and urlencoded (%utf-8-text content))))
    (cond (text
           (values text headers))
          ((or urlencoded multipart)
           (values content
                   (substitute (cons (car entry) (concatenate 'string " " type))
                               entry headers :test #'eq)))
          ((and content (null entry) (typep content '(or string vector)))
           ;; No Content-Type given: dexador would write text/plain (#35).
           ;; A header with a NIL value makes it write none, as requests
           ;; and httpx send a raw body.
           (values content (append headers (list (cons "content-type" nil)))))
          (t
           (values content headers)))))

;;; Request-head checks (#56). dexador writes the method, target and
;;; headers as given, so CR / LF in a value would split the request.
;;; http-protocol#95 is to export these checks; until then the backend
;;; checks itself.

(defun %token-char-p (char)
  "RFC 9110 §5.6.2 tchar."
  (or (char<= #\a char #\z)
      (char<= #\A char #\Z)
      (char<= #\0 char #\9)
      (find char "!#$%&'*+-.^_`|~")))

(defun %token-p (string)
  (and (plusp (length string)) (every #'%token-char-p string)))

(defun %check-request-head (method url headers)
  "Signal HTTP-PROTOCOL-ERROR, before anything is sent, unless METHOD and
   each header name are RFC 9110 tokens, no header value holds CR, LF or NUL,
   and URL (the request target) has no space or control character. The
   report names the header, never its value (it may be a secret)."
  (flet ((refuse (control &rest args)
           (error 'http-protocol-error
                  :message (format nil "http-backend-dexador: ~?, refused before sending"
                                   control args))))
    (unless (%token-p (string method))
      (refuse "the method is not an RFC 9110 token"))
    (when (find-if (lambda (c) (or (char<= c #\Space) (char= c (code-char 127)))) url)
      (refuse "the request target has a space or a control character"))
    (loop for (name . value) in headers
          for name* = (string name)
          unless (%token-p name*)
            do (refuse "a header name is not an RFC 9110 token (~D characters)" (length name*))
          when (and value
                    (find-if (lambda (c) (member c '(#\Return #\Linefeed #\Nul)))
                             (princ-to-string (reveal value))))
            do (refuse "the value of header ~A has CR, LF or NUL" name*))))

(defun %redirect-status-p (status)
  (and (member status '(301 302 303 307 308)) t))

(defun %same-origin-p (url other)
  "True when URL and OTHER have the same scheme, host and port."
  (let ((a (quri:uri url)) (b (quri:uri other)))
    (and (string-equal (quri:uri-scheme a) (quri:uri-scheme b))
         (string-equal (quri:uri-host a) (quri:uri-host b))
         (eql (quri:uri-port a) (quri:uri-port b)))))

(defun %redirect-url (url location)
  "LOCATION, a redirect's Location header, resolved against URL. → the
   absolute URL to follow, without userinfo (as dexador). Signals
   HTTP-REDIRECT-ERROR for a scheme other than http and https."
  (let ((next (quri:merge-uris (quri:uri location) (quri:uri url))))
    (unless (member (quri:uri-scheme next) '("http" "https") :test #'string-equal)
      (error 'http-redirect-error
             :message (format nil "http-backend-dexador: disallowed redirect scheme ~A (Location ~A)"
                              (quri:uri-scheme next) location)))
    (setf (quri:uri-userinfo next) nil)
    (quri:render-uri next)))

(defun %redirect-method (status method)
  "The method a STATUS redirect of METHOD goes out with (RFC 9110 §15.4, as
   the Fetch standard has it, and as http-backend-async does): 303 makes
   anything but HEAD a GET, 301 and 302 make only POST a GET. 307, 308 and
   every other case keep METHOD. requests also makes a 302 of any method but
   HEAD a GET; the RFC does not."
  (let ((name (string-upcase (string method))))
    (if (or (and (= status 303) (string/= name "HEAD"))
            (and (member status '(301 302)) (string= name "POST")))
        :get
        method)))

(defun %redirect-request (status url next method headers content)
  "The request a STATUS redirect from URL to NEXT makes, by
   http-backend-async's rules. → (values method headers content)

   The method is %REDIRECT-METHOD's: 303 makes anything but HEAD a GET, 301
   and 302 make only POST a GET. A hop that keeps its method sends CONTENT
   again, except after a 303; one that does not drops the body and the
   headers that describe it. Host is always dropped (dexador writes NEXT's),
   and on another origin so are Authorization, Proxy-Authorization and
   Cookie, as dexador's own redirects did; the cookie jar adds NEXT's
   cookies."
  (let* ((next-method (%redirect-method status method))
         (keep (and (/= status 303) (eq next-method method)))
         (drop (append '("host")
                       (unless keep
                         '("content-type" "content-length" "content-encoding"
                           "transfer-encoding"))
                       (unless (%same-origin-p url next)
                         '("authorization" "proxy-authorization" "cookie")))))
    (values next-method
            (remove-if (lambda (header) (member (car header) drop :test #'string-equal))
                       headers)
            (and keep content))))

(defun %follow-redirects (call finish url method headers content max-redirects)
  "Send a request and follow its redirects (#33). CALL makes one dexador
   request that does not follow them: (CALL url method headers content) →
   (values body status headers uri failed-p). FINISH makes the response:
   (FINISH body status headers uri history settle) → an HTTP-RESPONSE.
   → (values response failed-p)

   A redirect (301 302 303 307 308 with a Location) is followed while
   MAX-REDIRECTS allows; with MAX-REDIRECTS 0 it is the response. Each one
   followed goes into the final response's RESPONSE-HISTORY, oldest first,
   with its body read (SETTLE). One more than MAX-REDIRECTS signals
   HTTP-REDIRECT-ERROR, as on http-backend-async. Dexador followed them
   itself and kept only the last response; its GET after a 303 also sent
   the POST body again, and its Host for another origin lost the port."
  (loop with history = '()
        for hops from 0
        do (multiple-value-bind (body status resp-headers uri failed)
               (funcall call url method headers content)
             (let ((location (and (%redirect-status-p status)
                                  (gethash "location" resp-headers))))
               (when (or (not (stringp location)) (zerop max-redirects))
                 (return (values (funcall finish body status resp-headers uri
                                          (reverse history) nil)
                                 failed)))
               (when (>= hops max-redirects)
                 (error 'http-redirect-error
                        :message (format nil "http-backend-dexador: exceeded max-redirects (~D) at ~A"
                                         max-redirects url)))
               (push (funcall finish body status resp-headers uri nil t) history)
               (let ((next (%redirect-url url location)))
                 (multiple-value-setq (method headers content)
                                      (%redirect-request status url next method headers content))
                 (setf url next))))))

(defun %sleep-before-retry (seconds)
  (when (and seconds (plusp seconds))
    (sleep seconds)))

(defun %send-with-retry (request client thunk)
  "Call THUNK (one request with its redirects, → (values response
   failed-p)) under the request's or client's HTTP-RETRY policy, as
   http-backend-async's SEND does (#22). A retryable status (by
   RETRY-SHOULD-RETRY-P) drops the response, closing a streamed body, and
   tries again after RETRY-DELAY-SECONDS (Retry-After when the policy
   respects it); so does an HTTP-ERROR the policy retries (a connection,
   TLS or timeout failure on a method it allows). When the tries run out the
   last response is returned, or the last condition signalled."
  (let ((retry (effective-retry request client))
        (method (http-request-method request)))
    (loop for attempt from 1
          do (multiple-value-bind (res failed)
                 (handler-case (funcall thunk)
                   (http-error (e)
                     (if (retry-should-retry-p retry attempt method :condition e)
                         (progn (%sleep-before-retry (retry-delay-seconds retry attempt))
                                nil)
                         (error e))))
               (when res
                 (if (retry-should-retry-p retry attempt method
                                           :status (response-status res)
                                           :response res)
                     (let ((body (response-body res)))
                       (when (streamp body)
                         (ignore-errors (close body)))
                       (%sleep-before-retry
                        (retry-delay-seconds retry attempt :response res)))
                     (return (values res failed))))))))

(defmethod send ((backend dexador-backend) client request &key)
  ;; Dexador is HTTP/1.1 only — refuse forced HTTP/2 up front.
  (ensure-http-version-available
   (effective-http-version client request)
   :http/1.1
   :backend-name "dexador")
  (let* ((url (http-request-url request))
         (method (http-request-method request))
         (headers (%merge-headers (http-client-headers client)
                                  (http-request-headers request)))
         (ae (%accept-encoding-header (http-request-accept-encoding request)))
         (max-redirects (or (http-request-max-redirects request)
                            (http-client-max-redirects client)
                            5))
         (proxy (%dexador-proxy request client url))
         (verify (http-client-verify client))
         (want-stream (http-request-want-stream request))
         (cookie-jar (resolve-cookie-jar client request :url url))
         (header-limit (client-response-limit client :max-response-header-octets))
         (body-limit (client-response-limit client :max-response-body-octets))
         (codings-limit (client-response-limit client :max-content-codings)))
    (setf headers (inject-auth-range-headers
                   headers
                   :auth (effective-auth client request)
                   :range (http-request-range request)))
    (when ae
      (setf headers (acons "accept-encoding" ae
                           (remove "accept-encoding" headers
                                   :key #'car :test #'string-equal))))
    (multiple-value-bind (content extra-headers content-length)
        (%request-body request)
      (setf headers (%merge-extra-headers headers extra-headers))
      (when content-length
        (setf headers (%merge-extra-headers
                       headers
                       (list (cons "content-length"
                                   (princ-to-string content-length))))))
      ;; Real dexador cannot write Gray streams (no stream typecase). Tests
      ;; bind *dexador-request-fn*. Production stream uploads → async backend.
      (when (and (streamp content) (null *dexador-request-fn*))
        (error 'unsupported-operation
               :operation :stream-body
               :message
               "http-backend-dexador: streaming request bodies need http-backend-async (or pass octets); dexador has no stream writer"))
      (multiple-value-setq (content headers) (%dexador-content content headers))
      (multiple-value-bind (connect-timeout read-timeout total explicit-read)
          (%dexador-timeouts request client)
        (let* ((lisp-bio (%needs-lisp-bio-p url explicit-read want-stream max-redirects))
               ;; A pooled connection keeps the read timeout, BIO and
               ;; certificate check it was opened with: take one only from
               ;; the pool of connections opened the way this request would
               ;; open one. The redirects it follows use the same pool and
               ;; proxy, as when dexador followed them.
               (pool (%connection-pool
                      (%pool-key url read-timeout lisp-bio proxy verify))))
          (flet ((call (url method headers content)
                   (%check-request-head method url headers)
                   ;; One request, redirects not followed. → (values body
                   ;; status headers uri failed-p); FAILED-P for a 4xx/5xx.
                   (multiple-value-bind (body status resp-headers uri failed)
                       (handler-case
                           (multiple-value-bind (body status resp-headers uri)
                               (%call-with-connection-pool
                                pool url (and (%idempotent-method-p method) t)
                                (lambda ()
                                  (let ((dexador:*max-response-header-octets* header-limit)
                                        ;; dexador applies it to a body it reads whole: declared length,
                                        ;; chunked wire octets, gzip/deflate decoded (#59).
                                        (dexador:*max-response-body-octets* body-limit))
                                    (%call-dexador
                                     url
                                     :method method
                                     :headers headers
                                     :content content
                                     :cookie-jar cookie-jar
                                     :connect-timeout connect-timeout
                                     :read-timeout read-timeout
                                     :max-redirects 0
                                     :proxy proxy
                                     :insecure (not verify)
                                     ;; A streamed body reaches the caller as a binary
                                     ;; stream (http-protocol buffers octets): without
                                     ;; this a text/* body was a character stream.
                                     :force-binary (or (http-request-force-binary request)
                                                       (and want-stream t))
                                     :want-stream want-stream
                                     :keep-alive t
                                     :use-connection-pool t))))
                             (values body status resp-headers uri nil))
                         (dexador:http-request-failed (e)
                           (when (%proxy-refusal-p e)
                             (error 'http-connection-error
                                    :message (format nil "dexador: ~A" (%condition-text e))))
                           (values (dexador:response-body e)
                                   (dexador:response-status e)
                                   (dexador:response-headers e)
                                   (dexador:request-uri e)
                                   t)))
                       (values (%checked-body body method status resp-headers pool read-timeout lisp-bio)
                               status resp-headers uri failed)))
                 (finish (body status resp-headers uri history settle)
                   ;; SETTLE (a redirect in the history): read a streamed
                   ;; body to the end, which releases its connection.
                   (let* ((final-url (if (typep uri 'quri:uri)
                                         (quri:render-uri uri)
                                         (if uri (princ-to-string uri) url)))
                          (set-cookies (merge-response-cookies
                                        cookie-jar final-url resp-headers)))
                     (multiple-value-bind (body* headers*)
                         (apply-response-content-encoding
                          (%wrap-streamed-body body pool read-timeout lisp-bio)
                          resp-headers
                          :decompress (http-request-decompress request)
                          :max-octets
                          (and (not (streamp body)) body-limit)
                          :max-codings
                          codings-limit)
                       (when (and settle (streamp body*))
                         (setf body* (with-open-stream (s body*) (slurp-octets s))))
                       (make-instance 'http-response
                                      :status status
                                      :headers headers*
                                      :body body*
                                      :url final-url
                                      :cookies set-cookies
                                      :history history
                                      :http-version :http/1.1
                                      :request request)))))
            (multiple-value-bind (res failed)
                (%send-with-retry
                 request client
                 (lambda ()
                   (handler-bind
                       ((error
                         (lambda (c)
                           (when (and (%timeout-error-p c)
                                      (not (typep c 'http-timeout-error)))
                             (error 'http-timeout-error
                                    :message (princ-to-string c)))
                           (let ((mapped (%transport-condition c)))
                             (when mapped
                               (error mapped))))))
                     (%call-with-timeouts
                      (lambda ()
                        (%follow-redirects #'call #'finish
                                           url method headers content max-redirects))
                      :total total :read explicit-read :lisp-bio lisp-bio))))
              (if (and failed (http-request-raise-for-status request))
                  (raise-for-status res)
                  res))))))))