;;;; Edge cases for #23 (proxy resolution) and #24 (TOTAL deadline, HTTPS read
;;;; phase through the Lisp BIO). Loopback only, no network.

(in-package #:http-backend-dexador/tests)

(defun %drip-server (chunks interval &key tls (total-sleep 0))
  "Loopback server for one request: after the request head it sleeps
   TOTAL-SLEEP s, sends headers for a CHUNKS-octet body, then one octet every
   INTERVAL s. → (values port thread head-box) where (CAR HEAD-BOX) is the
   request head the server read (a string)."
  (let* ((server (usocket:socket-listen "127.0.0.1" 0
                                        :reuse-address t
                                        :element-type '(unsigned-byte 8)))
         (port (usocket:get-local-port server))
         (head-box (list nil))
         (thread
           (bt:make-thread
            (lambda ()
              (handler-case
                  (unwind-protect
                       (let* ((client (usocket:socket-accept server))
                              (raw (usocket:socket-stream client))
                              (stream
                                (if tls
                                    (cl+ssl:make-ssl-server-stream
                                     raw
                                     :certificate (namestring (merge-pathnames "server.crt" *test-certs*))
                                     :key (namestring (merge-pathnames "server.key" *test-certs*)))
                                    raw)))
                         (unwind-protect
                              (let ((head (make-array 0 :element-type '(unsigned-byte 8)
                                                        :adjustable t :fill-pointer 0)))
                                (loop with tail = 0
                                      for b = (read-byte stream nil nil)
                                      while b
                                      do (vector-push-extend b head)
                                         (setf tail (logand #xffffffff (logior (ash tail 8) b)))
                                      until (= tail #x0d0a0d0a))
                                (setf (car head-box) (map 'string #'code-char head))
                                (sleep total-sleep)
                                (write-sequence
                                 (%bytes (format nil "HTTP/1.1 200 OK~C~CContent-Length: ~D~C~CConnection: close~C~C~C~C"
                                                 #\Return #\Newline chunks #\Return #\Newline
                                                 #\Return #\Newline #\Return #\Newline))
                                 stream)
                                (finish-output stream)
                                (dotimes (i chunks)
                                  (sleep interval)
                                  (write-byte (char-code #\d) stream)
                                  (finish-output stream)))
                           (ignore-errors (close stream))
                           (ignore-errors (usocket:socket-close client))))
                    (usocket:socket-close server))
                (error () nil)))
            :name "http-backend-dexador drip origin")))
    (values port thread head-box)))

(defun %timed-send (url timeout)
  "SEND a GET to URL with TIMEOUT on a fresh dexador backend.
   → (values result seconds); RESULT is the response or the condition."
  (let* ((backend (make-dexador-backend))
         (client (make-http-client backend :verify nil))
         (start (get-internal-real-time))
         (res (handler-case
                  (send backend client (make-http-request :url url :timeout timeout))
                (error (e) e))))
    (values res (%seconds-since start))))

;;; #24 — which requests take the Lisp BIO / a fresh connection

(deftest explicit-read-phase-decision
  (flet ((phases (timeout)
           (multiple-value-list
            (http-backend-dexador::%dexador-timeouts
             (make-http-request :url "https://example.com/" :timeout timeout)
             (make-http-client (make-instance 'dexador-backend))))))
    (destructuring-bind (c r total explicit) (phases 2.0)
      (ok (and (= 2 c) (= 2 r) (= 2.0 total) (null explicit))
          "a bare number is TOTAL: deadline, no separate read phase"))
    (destructuring-bind (c r total explicit) (phases '(:connect 5 :read 1))
      (declare (ignore c r))
      (ok (and (null total) (= 1 explicit)) ":read with no :total is an explicit read phase"))
    (destructuring-bind (c r total explicit) (phases '(:read 1 :total 5))
      (declare (ignore c r))
      (ok (and (= 5 total) (= 1 explicit)) "a read shorter than the total still counts"))
    (destructuring-bind (c r total explicit) (phases '(:read 10 :total 5))
      (declare (ignore c r))
      (ok (and (= 5 total) (null explicit)) "a read longer than the total is covered by the deadline"))))

(defun %seen-pooling (url timeout &key (method :get) proxy max-redirects)
  "SEND one mocked request. → (keep-alive use-connection-pool unwrap-p pool)
   as dexador saw them; POOL is the DEXADOR:*CONNECTION-POOL* bound."
  (let* ((seen nil)
         (*dexador-request-fn*
          (lambda (u &key keep-alive use-connection-pool &allow-other-keys)
            (setf seen (list keep-alive use-connection-pool
                             cl+ssl:*default-unwrap-stream-p*
                             dexador:*connection-pool*))
            (values (%bytes "ok") 200 (%ht) u))))
    (send (make-instance 'dexador-backend)
          (make-http-client (make-instance 'dexador-backend)
                            :proxy (make-http-proxy-config :system nil :use-system-proxy nil))
          (make-http-request :url url :timeout timeout :method method :proxy proxy
                             :max-redirects max-redirects))
    seen))

(deftest lisp-bio-requests-use-their-own-pool
  (flet ((flags (url timeout) (subseq (%seen-pooling url timeout) 0 3))
         (pool (url timeout &rest keys) (fourth (apply #'%seen-pooling url timeout keys))))
    #-(and (or windows win32) (not miser))
    (ok (equal '(t t nil) (flags "https://example.com/" '(:read 1)))
        "HTTPS + explicit read: keep-alive and a pool, Lisp BIO")
    #+(and (or windows win32) (not miser))
    (ok (equal '(t t t) (flags "https://example.com/" '(:read 1)))
        "Windows: dexador runs over WinHTTP, whose receive timeout holds for HTTPS")
    (progn
      #-(and (or windows win32) (not miser))
      (ok (equal '(t t nil) (flags "http://example.com/" '(:read 1)))
          "plain HTTP that follows redirects: the pool, keep-alive and the Lisp BIO, for a redirect to https:// (#24)")
      #+(and (or windows win32) (not miser))
      (ok (equal '(t t t) (flags "http://example.com/" '(:read 1)))
          "Windows: plain HTTP keeps the default BIO setting")
      (ok (equal '(t t t)
                 (subseq (%seen-pooling "http://example.com/" '(:read 1) :max-redirects 0) 0 3))
          "plain HTTP with :max-redirects 0 opens no TLS: the default BIO setting"))
    (ok (equal '(t t t) (flags "https://example.com/" 5))
        "HTTPS with a TOTAL only keeps the pool and the socket BIO")
    (testing "a pooled connection is only handed to a request that would open it the same way"
      (let ((http-1 (pool "http://example.com/" '(:read 1)))
            (http-2 (pool "http://example.com/" '(:read 2)))
            (https-5 (pool "https://example.com/" 5))
            (https-9 (pool "https://example.com/" 9)))
        (ok (eq http-1 (pool "http://example.com/" '(:read 1))) "same read timeout: same pool")
        (ok (not (eq http-1 http-2)) "plain HTTP: another read timeout, another pool")
        (ok (not (eq http-1 dexador:*connection-pool*)) "never dexador's global pool")
        (ok (eq https-5 https-9)
            "HTTPS over the socket BIO: one pool (that BIO never sees the read timeout)")
        #-(and (or windows win32) (not miser))
        (ok (not (eq https-5 (pool "https://example.com/" '(:read 1))))
            "HTTPS over the Lisp BIO: its own pool")
        (ok (not (eq http-1 (pool "http://example.com/" '(:read 1)
                                  :proxy "http://proxy.test:3128")))
            "a proxied request never shares a direct request's pool")))
    (testing "POST and PATCH start from an empty pool (dexador resends on a reused one)"
      (let ((get-pool (pool "http://example.com/" '(:read 1))))
        (dolist (method '(:post :patch))
          (let ((p (pool "http://example.com/" '(:read 1) :method method)))
            (ok (and p (not (eq p get-pool)) (not (eq p dexador:*connection-pool*)))
                (format nil "~A: a staging pool, not the shared one" method))))
        (dolist (method '(:put :delete :head :options))
          (ok (eq get-pool (pool "http://example.com/" '(:read 1) :method method))
              (format nil "~A is idempotent: the shared pool" method)))))))

;;; #24 — live loopback: deadlines fire, progress is not cut off

(deftest https-read-phase-lets-a-progressing-body-through
  (testing "HTTPS :read 1, body arrives one octet every 0.4 s for 2.4 s"
    (multiple-value-bind (port thread) (%drip-server 6 0.4 :tls t)
      (multiple-value-bind (res secs)
          (%timed-send (format nil "https://127.0.0.1:~D/" port) '(:connect 5 :read 1))
        (%finish-server port thread)
        (ok (typep res 'http-response) (format nil "got ~A after ~,1F s" res secs))
        (when (typep res 'http-response)
          (ok (equalp (%bytes "dddddd") (response-body res))))))))

(deftest https-total-deadline-fires
  ;; Windows too: WinHTTP's blocking calls see no deadline, and SEND waits
  ;; for them no longer than TOTAL (#29).
  (testing "HTTPS :timeout 1 (TOTAL) on a body that needs 2.4 s"
    (multiple-value-bind (port thread) (%drip-server 6 0.4 :tls t)
      (multiple-value-bind (res secs)
          (%timed-send (format nil "https://127.0.0.1:~D/" port) 1)
        (%finish-server port thread)
        (ok (typep res 'http-timeout-error)
            (format nil "got ~A after ~,1F s" (type-of res) secs))
        (ok (< secs 2.0) (format nil "returned after ~,1F s" secs))))))

(deftest http-total-deadline-fires
  (testing "plain HTTP :timeout 1 (TOTAL) on a body that needs 2.4 s"
    (multiple-value-bind (port thread) (%drip-server 6 0.4)
      (multiple-value-bind (res secs)
          (%timed-send (format nil "http://127.0.0.1:~D/" port) 1)
        (%finish-server port thread)
        (ok (typep res 'http-timeout-error)
            (format nil "got ~A after ~,1F s" (type-of res) secs))
        (ok (< secs 2.0) (format nil "returned after ~,1F s" secs))))))

(deftest https-read-and-total-the-shorter-wins
  (testing "HTTPS (:read 5 :total 1) on a server silent for 4 s: the total fires"
    (multiple-value-bind (port thread) (%drip-server 1 0 :tls t :total-sleep 4)
      (multiple-value-bind (res secs)
          (%timed-send (format nil "https://127.0.0.1:~D/" port) '(:read 5 :total 1))
        (%finish-server port thread)
        (ok (typep res 'http-timeout-error)
            (format nil "got ~A after ~,1F s" (type-of res) secs))
        ;; Windows as well (#29): WinHTTP's receive timeout, capped at the
        ;; total, fired there after 1.3 s to more than 4 s, so SEND no longer
        ;; waits for WinHTTP past TOTAL.
        (ok (< secs 2.5) (format nil "returned after ~,1F s" secs))))))

(deftest total-watchdog
  (let ((watch #'http-backend-dexador::%call-with-watchdog)
        (gave-up (lambda () :gave-up)))
    (testing "a call that ends in time: its values, or its condition signalled again here"
      (ok (equal '(1 2) (multiple-value-list (funcall watch 5 (lambda () (values 1 2)) gave-up))))
      (let* ((c (make-condition 'simple-error :format-control "boom"))
             (seen (handler-case (funcall watch 5 (lambda () (error c)) gave-up)
                     (error (e) e))))
        (ok (eq c seen) (format nil "the same condition: ~A" seen))))
    (testing "a call that outlasts SECONDS: ON-TIMEOUT after SECONDS, the call left to end on its own"
      (let* ((ended (list nil))
             (start (get-internal-real-time))
             (res (funcall watch 0.3 (lambda () (sleep 1) (setf (car ended) t) :late) gave-up))
             (secs (%seconds-since start)))
        (ok (eq :gave-up res) (format nil "got ~S" res))
        (ok (< 0.25 secs 0.9) (format nil "after ~,2F s" secs))
        (ok (not (car ended)) "the call had not ended yet")
        (sleep 1.2)
        (ok (car ended) "it ran to its end, and its value went nowhere")))
    (testing "no time left: ON-TIMEOUT, and the call never starts"
      (let ((ran (list nil)))
        (ok (eq :gave-up (funcall watch 0 (lambda () (setf (car ran) t)) gave-up)))
        (ok (eq :gave-up (funcall watch -1 (lambda () (setf (car ran) t)) gave-up)))
        (sleep 0.1)
        (ok (not (car ran)) "never called")))))

(deftest detached-dexador-call
  (flet ((cookie (name)
           (cl-cookie:make-cookie :name name :value "1" :domain "example.com" :path "/")))
    (let* ((jar (cl-cookie:make-cookie-jar :cookies (list (cookie "a"))))
           (args (list :method :get :cookie-jar jar))
           (seen nil)
           (call (let ((dexador:*verbose* :from-the-caller))
                   (http-backend-dexador::%detached-dexador-call
                    (lambda (url &key method cookie-jar)
                      (setf seen (list url method dexador:*verbose* cookie-jar))
                      (cl-cookie:merge-cookies cookie-jar (list (cookie "b")))
                      :done)
                    "https://example.com/" args)))
           (thread (bt:make-thread call :name "detached-dexador-call test")))
      (bt:join-thread thread)
      (destructuring-bind (url method verbose seen-jar) seen
        (ok (and (equal "https://example.com/" url) (eq :get method)) "URL and ARGS reach dexador")
        (ok (eq :from-the-caller verbose)
            "dexador's specials are bound in the other thread as they were in the caller")
        (ok (and (not (eq jar seen-jar))
                 (equal '("a" "b") (mapcar #'cl-cookie:cookie-name
                                           (cl-cookie:cookie-jar-cookies seen-jar))))
            "the call gets a copy of the jar, with the caller's cookies")
        (ok (equal '("a") (mapcar #'cl-cookie:cookie-name (cl-cookie:cookie-jar-cookies jar)))
            "a cookie it merges stays out of the caller's jar")
        (ok (eq jar (getf args :cookie-jar)) "ARGS are not changed")))))

;;; #23 — proxy URL reaches real dexador; SOCKS shapes

(deftest proxy-config-live-http-proxy
  (testing "real dexador sends the request for an unresolvable origin to the resolved HTTP proxy"
    (multiple-value-bind (port thread head) (%drip-server 2 0)
      (let* ((backend (make-dexador-backend))
             (client (make-http-client
                      backend
                      :proxy (make-http-proxy-config
                              :proxy (format nil "http://127.0.0.1:~D" port)
                              :system nil)))
             (res (handler-case
                      (send backend client
                            (make-http-request :url "http://origin.test/path?q=1" :timeout 5))
                    (error (e) e))))
        (%finish-server port thread)
        #+(and (or windows win32) (not miser))
        (ok (typep res 'unsupported-operation)
            (format nil "Windows: dexador's WinHTTP backend has no proxy support, so a configured proxy is an error, not a silent bypass (got ~A)" res))
        #-(and (or windows win32) (not miser))
        (if http-backend-dexador::*dexador-absolute-form*
            (progn
              (ok (typep res 'http-response) (format nil "got ~A" res))
              ;; It reached the proxy, which origin.test (no DNS) could not
              ;; without it. The request line's absolute-form (dexador 0.9.16.1)
              ;; is checked by plain-http-proxy-request-is-absolute-form.
              (ok (and (car head)
                       (search "/path?q=1 HTTP/1.1" (car head))
                       (search "Host: origin.test" (car head)))
                  (format nil "proxy saw ~S" (car head))))
            (ok (typep res 'unsupported-operation)
                (format nil "dexador older than 0.9.16.1: refused, not sent in origin-form (got ~A)" res)))))))

(deftest socks-proxy-shapes
  (flet ((seen (proxy)
           (%seen-proxy (make-http-client (make-instance 'dexador-backend)
                                          :proxy (make-http-proxy-config :proxy proxy
                                                                         :system nil))
                        (make-http-request :url "https://example.com/"))))
    (ok (equal "socks5://127.0.0.1:1080" (seen "socks5h://127.0.0.1:1080"))
        "socks5h → dexador's socks5 (it sends the host name)")
    (ok (equal "socks5://127.0.0.1:1080" (seen "socks5://127.0.0.1:1080")))
    (ok (signals (seen "socks4://127.0.0.1:1080") 'unsupported-operation)
        "dexador has no SOCKS4")
    (ok (signals (seen "socks5://u:p@127.0.0.1:1080") 'unsupported-operation)
        "dexador's SOCKS5 has no authentication")))

(deftest https-proxy-refused-without-credentials-in-message
  (let ((c (handler-case
               (%seen-proxy (make-http-client
                             (make-instance 'dexador-backend)
                             :proxy (make-http-proxy-config
                                     :proxy "https://user:secret@proxy.test:443"
                                     :system nil))
                            (make-http-request :url "https://example.com/"))
             (unsupported-operation (e) e))))
    (ok (typep c 'unsupported-operation)
        "an https:// proxy is refused: dexador would speak plain TCP to it")
    (ok (not (search "secret" (princ-to-string c)))
        (format nil "the message leaves the proxy credentials out: ~A" c))))
