;;;; #22: SEND honours the HTTP-RETRY policy and maps socket and stream
;;;; failures to HTTP-CONNECTION-ERROR. #31: a TLS failure is an
;;;; HTTP-TLS-ERROR with the OpenSSL reason. #35: a raw body without a
;;;; Content-Type goes out without one.

(in-package #:http-backend-dexador/tests)

(defun %closed-port ()
  "A loopback port nothing listens on."
  (let* ((server (usocket:socket-listen "127.0.0.1" 0 :reuse-address t))
         (port (usocket:get-local-port server)))
    (usocket:socket-close server)
    port))

(defun %send-result (client request)
  (handler-case (send (http-client-backend client) client request)
    (error (e) e)))

(deftest refused-connection-is-http-connection-error
  (testing "GET to a closed loopback port: HTTP-CONNECTION-ERROR"
    (let* ((backend (make-dexador-backend))
           (client (make-http-client backend))
           (r (%send-result client
                            (make-http-request
                             :url (format nil "http://127.0.0.1:~D/" (%closed-port))
                             :timeout 5))))
      (ok (typep r 'http-connection-error) (%describe-outcome r)))))

(defun %flaky-dexador (fail-times failure &optional (status 200))
  "A *DEXADOR-REQUEST-FN* that signals FAILURE (a function of no arguments)
   on its first FAIL-TIMES calls, then answers STATUS. → (values fn calls)
   where (CAR CALLS) counts the calls."
  (let ((calls (list 0)))
    (values (lambda (url &rest args)
              (declare (ignore args))
              (if (<= (incf (car calls)) fail-times)
                  (funcall failure)
                  (values (%bytes "ok") status (%ht "content-type" "text/plain") url)))
            calls)))

(defun %socket-failure ()
  (error 'usocket:connection-reset-error))

(deftest-parametrize retry-policy-on-connection-failures
    ((method retry fail-times want-calls want-ok)
     :ids ("get-retried" "get-exhausted" "post-not-retried" "no-policy")
     (:get (make-http-retry :total 2 :backoff-factor 0) 2 3 t)
     (:get (make-http-retry :total 1 :backoff-factor 0) 2 2 nil)
     (:post (make-http-retry :total 2 :backoff-factor 0) 1 1 nil)
     (:get nil 1 1 nil))
  (testing (format nil "~A with ~A, ~D connection failure~:P first"
                   method (and retry (retry-total retry)) fail-times)
    (multiple-value-bind (fn calls) (%flaky-dexador fail-times #'%socket-failure)
      (let* ((*dexador-request-fn* fn)
             (backend (make-dexador-backend))
             (client (make-http-client backend :retry retry))
             (r (%send-result client (make-http-request :method method
                                                        :url "http://example.test/"))))
        (ok (= want-calls (car calls)) (format nil "~D calls" (car calls)))
        (if want-ok
            (ok (and (typep r 'http-response) (= 200 (response-status r)))
                (%describe-outcome r))
            (ok (typep r 'http-connection-error) (%describe-outcome r)))))))

(deftest retry-policy-on-status
  (testing "GET answered 503 twice, then 200, under :retry 3: the 200 comes back after 3 calls"
    (let* ((calls 0)
           (*dexador-request-fn*
             (lambda (url &rest args)
               (declare (ignore args))
               (values (%bytes "x") (if (<= (incf calls) 2) 503 200)
                       (%ht "content-type" "text/plain") url)))
           (backend (make-dexador-backend))
           (client (make-http-client backend
                                     :retry (make-http-retry :total 3 :backoff-factor 0)))
           (r (%send-result client (make-http-request :url "http://example.test/"))))
      (ok (= 3 calls) (format nil "~D calls" calls))
      (ok (and (typep r 'http-response) (= 200 (response-status r)))
          (%describe-outcome r))))
  (testing "request :retry wins over the client's: 503 comes back after one call with :retry 0"
    (let* ((calls 0)
           (*dexador-request-fn*
             (lambda (url &rest args)
               (declare (ignore args))
               (incf calls)
               (values (%bytes "x") 503 (%ht "content-type" "text/plain") url)))
           (backend (make-dexador-backend))
           (client (make-http-client backend
                                     :retry (make-http-retry :total 3 :backoff-factor 0)))
           (r (%send-result client (make-http-request :url "http://example.test/"
                                                      :retry 0))))
      (ok (= 1 calls) (format nil "~D calls" calls))
      (ok (and (typep r 'http-response) (= 503 (response-status r)))
          (%describe-outcome r)))))

(deftest-parametrize tls-verify-failure-is-http-tls-error
    ((timeout)
     :ids ("lisp-bio-pool" "socket-bio-pool")
     ('(:read 5))
     (nil))
  #+(or windows win32) (skip "Windows: dexador runs over WinHTTP")
  #-(or windows win32)
  (testing (format nil "#31: :verify t GET to the self-signed origin, timeout ~S: HTTP-TLS-ERROR naming the reason" timeout)
    (multiple-value-bind (r1) (%insecure-then-verifying timeout :first-verify t)
      (ok (typep r1 'http-tls-error) (%describe-outcome r1))
      (ok (and (typep r1 'condition)
               (search "certificate verify failed" (princ-to-string r1)))
          (%describe-outcome r1)))))

(deftest raw-content-without-content-type
  (testing "#35: POST of raw octets with no Content-Type: the origin sees none"
    (multiple-value-bind (result head seen)
        (%post-to-origin :content (%bytes "raw bytes"))
      (ok (and (typep result 'http-response) (= 200 (response-status result)))
          (%describe-outcome result))
      (ok (null (and head (%header-value head "content-type")))
          (format nil "Content-Type ~S" (and head (%header-value head "content-type"))))
      (ok (equalp (%bytes "raw bytes") seen) "the body arrives unchanged")
      (ok (equal "9" (and head (%header-value head "content-length")))))))
