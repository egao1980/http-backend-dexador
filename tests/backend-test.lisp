(in-package #:http-backend-dexador/tests)

(defun %bytes (s) (coerce-to-octets s))

(defun %ht (&rest kvs)
  (let ((ht (make-hash-table :test #'equal)))
    (loop for (k v) on kvs by #'cddr
          do (setf (gethash k ht) v))
    ht))

(deftest apply-ce-skips-dexador-gzip
  ;; Body already plain; CE says gzip (dexador already decoded).
  (multiple-value-bind (body headers)
      (apply-response-content-encoding
       (%bytes "hello")
       (%ht "content-encoding" "gzip" "content-type" "text/plain"))
    (ok (equalp (%bytes "hello") body))
    (ok (null (gethash "content-encoding" headers)))
    (ok (string= "text/plain" (gethash "content-type" headers)))))

(deftest apply-ce-decodes-br
  (testing "br (#66: http-encoding-brotli loads with this system)"
    (if (not (content-coding-supported-p :br))
        (skip "brotli native unavailable")
        (let* ((raw (%bytes "brotli body"))
               (enc (encode-content-coding :br raw :quality 4)))
          (multiple-value-bind (body headers)
              (apply-response-content-encoding
               enc (%ht "content-encoding" "br"))
            (ok (equalp raw body))
            (ok (null (gethash "content-encoding" headers))))))))

(deftest apply-ce-decodes-zstd
  (testing "zstd (#66: http-encoding-zstd loads with this system)"
    (if (not (content-coding-supported-p :zstd))
        (skip "zstd native unavailable")
        (let* ((raw (%bytes "zstd body"))
               (enc (encode-content-coding :zstd raw)))
          (multiple-value-bind (body headers)
              (apply-response-content-encoding
               enc (%ht "content-encoding" "zstd"))
            (ok (equalp raw body))
            (ok (null (gethash "content-encoding" headers))))))))

(deftest content-codings-load-with-the-system
  "#66: http-protocol 0.10.0's content-coding probe never runs ASDF at request
   time. The backends the dexador backend decodes and offers are dependencies,
   loaded with this system; Accept-Encoding offers br/zstd only when their
   optional native library is present."
  (let ((deps (asdf:system-depends-on (asdf:find-system "http-backend-dexador"))))
    (dolist (name '("http-encoding-chipz" "http-encoding-brotli" "http-encoding-zstd"))
      (ok (find name deps :test #'equal
                          :key (lambda (d) (if (consp d) (second d) d)))
          (format nil "~A is a dependency" name))
      (ok (asdf:component-loaded-p name) (format nil "~A loaded" name))))
  (ok (typep (make-dexador-backend) 'dexador-backend))
  (let ((codings (parse-content-encoding (default-accept-encoding :as :string))))
    (dolist (coding '(:gzip :deflate :br :zstd))
      (let ((supported (content-coding-supported-p coding))
            (offered (member coding codings)))
        (ok (eq (and supported t) (and offered t))
            (format nil "~A offered iff supported (supported ~A, offered ~A)"
                    coding supported offered))))
    (ok (equal codings (available-content-codings :warn nil))
        "default Accept-Encoding is the available codings")))

(defmacro %counting-calls ((fn counter) &body body)
  "Run BODY with FN's function cell replaced by a counter of calls."
  (let ((old (gensym "OLD")))
    `(let ((,old (fdefinition ',fn)))
       (flet ((install (function)
                #+sbcl (sb-ext:without-package-locks (setf (fdefinition ',fn) function))
                #-sbcl (setf (fdefinition ',fn) function)))
         (unwind-protect
              (progn
                (install (lambda (&rest args)
                           (incf ,counter)
                           (apply ,old args)))
                ,@body)
           (install ,old))))))

(deftest make-dexador-backend-never-touches-asdf
  "#66: the encodings load with the system, so MAKE-DEXADOR-BACKEND never
   calls ASDF or the probe (no recursive OPERATE in a consumer's test-op)."
  (let ((operate-calls 0)
        (probe-calls 0))
    (%counting-calls (asdf:operate operate-calls)
                     (%counting-calls (content-coding-supported-p probe-calls)
                                      (dotimes (i 3)
                                        (ok (typep (make-dexador-backend) 'dexador-backend)))))
    (ok (zerop operate-calls)
        (format nil "ASDF:OPERATE called ~D times" operate-calls))
    (ok (zerop probe-calls)
        (format nil "content-coding-supported-p called ~D times" probe-calls))))

(deftest send-via-mock-dexador
  (let* ((backend (make-instance 'dexador-backend))
         (client (make-http-client backend))
         (raw (%bytes "plain-response"))
         (*dexador-request-fn*
          (lambda (url &key method headers content &allow-other-keys)
            (declare (ignore content))
            (ok (eq method :get))
            (ok (search "gzip" (cdr (assoc "accept-encoding" headers
                                           :test #'string-equal))))
            (values raw 200
                    (%ht "content-type" "application/octet-stream"
                         "content-encoding" "gzip")
                    url))))
    (let ((res (send backend client
                     (make-http-request :method :get
                                        :url "https://example.com/"))))
      (ok (= 200 (response-status res)))
      (ok (equalp raw (response-body res)))
      (ok (null (response-header res "content-encoding")))
      (ok (eq :http/1.1 (response-http-version res))))))

(deftest http2-preference-not-available
  "Dexador has no HTTP/2 — forced :http/2 signals."
  (let* ((backend (make-instance 'dexador-backend))
         (client (make-http-client backend :http-version :http/2))
         (*dexador-request-fn*
          (lambda (&rest args)
            (declare (ignore args))
            (error "dexador should not be called for forced HTTP/2"))))
    (ok (signals (send backend client
                       (make-http-request :method :get
                                          :url "https://example.com/"))
                 'http-version-not-available)))
  (let* ((backend (make-instance 'dexador-backend))
         (client (make-http-client backend))
         (*dexador-request-fn*
          (lambda (&rest args)
            (declare (ignore args))
            (error "dexador should not be called for forced HTTP/2"))))
    (ok (signals (send backend client
                       (make-http-request :method :get
                                          :url "https://example.com/"
                                          :http-version :http/2))
                 'http-version-not-available))))

(deftest http-version-auto-and-11-ok
  (let* ((backend (make-instance 'dexador-backend))
         (client (make-http-client backend :http-version :auto))
         (*dexador-request-fn*
          (lambda (url &key &allow-other-keys)
            (values (%bytes "ok") 200 (%ht) url))))
    (let ((res (send backend client
                     (make-http-request :method :get
                                        :url "https://example.com/"
                                        :http-version :http/1.1))))
      (ok (eq :http/1.1 (response-http-version res))))))

(deftest request-content-encoding-gzip
  (let* ((backend (make-instance 'dexador-backend))
         (client (make-http-client backend))
         (seen-content nil)
         (seen-ce nil)
         (*dexador-request-fn*
          (lambda (url &key method headers content &allow-other-keys)
            (declare (ignore url method))
            (setf seen-content content
                  seen-ce (cdr (assoc "content-encoding" headers
                                      :test #'string-equal)))
            (values #() 204 (%ht) "https://example.com/"))))
    (send backend client
          (make-http-request :method :post
                             :url "https://example.com/"
                             :content (%bytes "payload")
                             :content-encoding :gzip))
    (ok (string= "gzip" seen-ce))
    (let ((octets (if (streamp seen-content)
                      (slurp-octets seen-content)
                      seen-content)))
      (ok (equalp (%bytes "payload")
                  (decode-content-coding :gzip octets))))))

(deftest request-form-data-urlencoded
  "http-protocol 0.2 :form-data → urlencoded + Content-Type. Dexador gets
   the encoded form: off Windows as a string (#32: it url-encodes any other
   urlencoded body again), which it writes as UTF-8."
  (let* ((backend (make-instance 'dexador-backend))
         (client (make-http-client backend))
         (seen-content nil)
         (seen-ct nil)
         (*dexador-request-fn*
          (lambda (url &key headers content &allow-other-keys)
            (declare (ignore url))
            (setf seen-content content
                  seen-ct (cdr (assoc "content-type" headers
                                      :test #'string-equal)))
            (values #() 204 (%ht) "https://example.com/"))))
    (send backend client
          (make-http-request :method :post
                             :url "https://example.com/"
                             :form-data '(("q" . "hi there"))))
    (ok (string-equal "application/x-www-form-urlencoded" seen-ct))
    #-(and (or windows win32) (not miser))
    (ok (stringp seen-content) "an urlencoded body reaches dexador as a string")
    (ok (equalp (%bytes "q=hi+there") (coerce-to-octets seen-content)))))

(deftest request-typed-data-text
  (let* ((backend (make-instance 'dexador-backend))
         (client (make-http-client backend))
         (seen-content nil)
         (seen-ct nil)
         (*dexador-request-fn*
          (lambda (url &key headers content &allow-other-keys)
            (declare (ignore url))
            (setf seen-content content
                  seen-ct (cdr (assoc "content-type" headers
                                      :test #'string-equal)))
            (values #() 204 (%ht) "https://example.com/"))))
    (send backend client
          (make-http-request :method :post
                             :url "https://example.com/"
                             :data "hello"
                             :data-type :text))
    (ok (search "text/plain" seen-ct :test #'char-equal))
    (ok (equalp (%bytes "hello")
                (if (streamp seen-content)
                    (slurp-octets seen-content)
                    seen-content)))))

(deftest response-data-with-deserializer
  (let* ((backend (make-instance 'dexador-backend))
         (client (make-http-client backend))
         (*dexador-request-fn*
          (lambda (url &key &allow-other-keys)
            (values (%bytes "{\"ok\":true}") 200
                    (%ht "content-type" "application/json")
                    url))))
    (let ((res (send backend client
                     (make-http-request :method :get
                                        :url "https://example.com/"))))
      (with-data-deserializer (:json (lambda (o)
                                       (babel:octets-to-string o :encoding :utf-8)))
        (ok (search "ok" (response-data res :json) :test #'char-equal))))))

(deftest request-stream-content-not-slurped
  "Stream :content stays a stream (buffered) for dexador."
  (let* ((backend (make-instance 'dexador-backend))
         (client (make-http-client backend))
         (seen-content nil)
         (*dexador-request-fn*
          (lambda (url &key content &allow-other-keys)
            (declare (ignore url))
            (setf seen-content content)
            (values #() 204 (%ht) "https://example.com/"))))
    (with-open-stream (src (make-octet-input-stream (%bytes "stream-body")))
      (send backend client
            (make-http-request :method :post
                               :url "https://example.com/"
                               :content src))
      (ok (streamp seen-content))
      (ok (equalp (%bytes "stream-body") (slurp-octets seen-content))))))

(deftest want-stream-wraps-buffered
  (let* ((backend (make-instance 'dexador-backend))
         (client (make-http-client backend))
         (*dexador-request-fn*
          (lambda (url &key want-stream &allow-other-keys)
            (ok want-stream)
            (values (make-octet-input-stream (%bytes "streamed"))
                    200 (%ht "content-type" "text/plain") url))))
    (let ((res (send backend client
                     (make-http-request :method :get
                                        :url "https://example.com/"
                                        :want-stream t))))
      (ok (streamp (response-body res)))
      (ok (typep (response-body res) 'buffered-binary-input-stream))
      (ok (equalp (%bytes "streamed") (slurp-octets (body-stream res)))))))

(deftest facade-with-backend
  (let* ((*http-backend* (make-instance 'dexador-backend))
         (*dexador-request-fn*
          (lambda (url &key &allow-other-keys)
            (values (%bytes "facade") 200 (%ht "content-type" "text/plain") url))))
    (let ((res (http:get "https://example.com/")))
      (ok (= 200 (response-status res)))
      (ok (equalp (%bytes "facade") (response-body res))))))

(deftest send-injects-auth-and-range
  (let* ((backend (make-instance 'dexador-backend))
         (client (make-http-client backend :auth '(:basic "user" "pass")))
         (seen-headers nil)
         (*dexador-request-fn*
          (lambda (url &key headers &allow-other-keys)
            (declare (ignore url))
            (setf seen-headers headers)
            (values #() 206 (%ht) "https://example.com/x"))))
    (send backend client
          (make-http-request :method :get
                             :url "https://example.com/x"
                             :range '(0 99)))
    (ok (string= "Basic dXNlcjpwYXNz"
                 (cdr (assoc "authorization" seen-headers :test #'string-equal))))
    (ok (string= "bytes=0-99"
                 (cdr (assoc "range" seen-headers :test #'string-equal))))))

(deftest send-applies-effective-timeout
  "Plist / HTTP-TIMEOUT / default-NIL all become numeric dexador deadlines."
  (let* ((backend (make-instance 'dexador-backend))
         (client (make-http-client backend))
         (seen-connect nil)
         (seen-read nil)
         (*dexador-request-fn*
          (lambda (url &key connect-timeout read-timeout &allow-other-keys)
            (declare (ignore url))
            (setf seen-connect connect-timeout
                  seen-read read-timeout)
            (values (%bytes "ok") 200 (%ht) "https://example.com/"))))
    (send backend client
          (make-http-request :method :get
                             :url "https://example.com/"
                             :timeout '(:connect 1 :read 2 :total 3)))
    (ok (= 1 seen-connect))
    (ok (= 2 seen-read)))
  (let* ((backend (make-instance 'dexador-backend))
         (client (make-http-client backend :timeout (make-http-timeout :total 9)))
         (seen-connect nil)
         (seen-read nil)
         (*dexador-request-fn*
          (lambda (url &key connect-timeout read-timeout &allow-other-keys)
            (declare (ignore url))
            (setf seen-connect connect-timeout
                  seen-read read-timeout)
            (values (%bytes "ok") 200 (%ht) "https://example.com/"))))
    (send backend client
          (make-http-request :method :get :url "https://example.com/"))
    (ok (= 9 seen-connect))
    (ok (= 9 seen-read)))
  (let* ((backend (make-instance 'dexador-backend))
         (client (make-http-client backend))
         (seen-connect nil)
         (*dexador-request-fn*
          (lambda (url &key connect-timeout &allow-other-keys)
            (declare (ignore url))
            (setf seen-connect connect-timeout)
            (values (%bytes "ok") 200 (%ht) "https://example.com/"))))
    (send backend client
          (make-http-request :method :get :url "https://example.com/"))
    (ok (integerp seen-connect))
    (ok (>= seen-connect 30)))
  ;; A fractional connect timeout rounds up to whole seconds (usocket/Windows
  ;; wants an integer millisecond count; 0.5 must not become "no timeout").
  (let* ((backend (make-instance 'dexador-backend))
         (client (make-http-client backend))
         (seen-connect nil)
         (seen-read nil)
         (*dexador-request-fn*
          (lambda (url &key connect-timeout read-timeout &allow-other-keys)
            (declare (ignore url))
            (setf seen-connect connect-timeout
                  seen-read read-timeout)
            (values (%bytes "ok") 200 (%ht) "https://example.com/"))))
    (send backend client
          (make-http-request :method :get
                             :url "https://example.com/"
                             :timeout '(:connect 0.5 :read 2.25)))
    (ok (eql 1 seen-connect))
    (progn
      ;; SBCL (usocket's fd-stream timeout) and Windows (dexador 0.9.16.5's
      ;; per-read WinHTTP deadline) keep a float, so it stays exact; other
      ;; Lisps get whole seconds.
      #+(or sbcl (and (or windows win32) (not miser)))
      (ok (= 2.25 seen-read) (format nil "read timeout ~S" seen-read))
      #-(or sbcl (and (or windows win32) (not miser)))
      (ok (eql 3 seen-read)))))

(define-condition %usocket-timeout-error (error) ()
  (:report (lambda (c s)
             (declare (ignore c))
             (format s "usocket timeout"))))

(deftest send-remaps-timeout-errors
  (let* ((backend (make-instance 'dexador-backend))
         (client (make-http-client backend))
         (*dexador-request-fn*
          (lambda (&rest args)
            (declare (ignore args))
            (error '%usocket-timeout-error))))
    (ok (signals (send backend client
                       (make-http-request :method :get
                                          :url "https://example.com/"))
                 'http-timeout-error))))

(deftest total-timeout-holds-on-every-lisp
  "A bare TOTAL timeout fires as HTTP-TIMEOUT-ERROR on every Lisp
   (io-socket deadline on SBCL, watchdog elsewhere)."
  (let* ((backend (make-dexador-backend))
         (client (make-http-client backend :verify nil))
         (start (get-internal-real-time))
         (result
           (handler-case
               (let ((*dexador-request-fn*
                       (lambda (url &rest args)
                         (declare (ignore url args))
                         (sleep 3)
                         (values (%bytes "late") 200 (%ht) "http://example.com/"))))
                 (send backend client
                       (make-http-request :method :get
                                          :url "http://example.com/"
                                          :timeout 0.3)))
             (error (e) e)))
         (secs (/ (- (get-internal-real-time) start)
                  (float internal-time-units-per-second 1d0))))
    (ok (typep result 'http-timeout-error) (format nil "got ~A" result))
    (ok (< secs 1.5) (format nil "returned after ~,1F s" secs))))

(deftest total-timeout-preserves-request-context
  (let* ((backend (make-dexador-backend))
         (client (make-http-client backend :verify nil))
         (caller (bt:current-thread))
         (worker nil)
         (deadline nil)
         (agent nil)
         (dexador.util:*default-user-agent* "watchdog-test")
         (*dexador-request-fn*
           (lambda (url &rest args)
             (declare (ignore args))
             (setf worker (bt:current-thread)
                   deadline io-socket:*io-deadline*
                   agent dexador.util:*default-user-agent*)
             (values (%bytes "ok") 200 (%ht) url))))
    (send backend client (make-http-request :method :get
                                            :url "http://example.com/"
                                            :timeout 5))
    (ok worker)
    #+(and sbcl (not (or windows win32)))
    (ok (eq caller worker) "native SBCL deadline")
    #-(and sbcl (not (or windows win32)))
    (ok (not (eq caller worker)) "the watchdog runs the selected request in a worker")
    (ok deadline "the request sees its I/O deadline")
    (ok (equal "watchdog-test" agent))))

(deftest send-passes-cookie-jar
  (let* ((backend (make-instance 'dexador-backend))
         (client (make-http-client backend))
         (seen-jar nil)
         (*dexador-request-fn*
           (lambda (url &key cookie-jar &allow-other-keys)
             (declare (ignore url))
             (setf seen-jar cookie-jar)
             (values #() 200
                     (%ht "set-cookie" "sid=abc; Path=/")
                     "https://example.com/"))))
    (let ((res (send backend client
                     (make-http-request :method :get
                                        :url "https://example.com/"
                                        :timeout 5
                                        :cookies '(("x" . "1"))))))
      ;; A timed-out worker may still be using its request jar.
      #+(and sbcl (not (or windows win32)))
      (ok (eq seen-jar (http-client-cookie-jar client)))
      #-(and sbcl (not (or windows win32)))
      (ok (not (eq seen-jar (http-client-cookie-jar client))))
      (ok (plusp (length (cl-cookie:cookie-jar-cookies seen-jar))))
      (ok (= 2 (length (cl-cookie:cookie-jar-cookies (http-client-cookie-jar client))))
          "the caller keeps both the request and response cookies")
      (ok (plusp (length (response-cookies res)))))))
