(in-package #:http-backend-dexador/tests)

;;; A body that ends before Content-Length or the last chunk (#58):
;;; HTTP-INCOMPLETE-RESPONSE, from SEND or from the body stream's read.

(defun %canned-origin (text)
  "Loopback origin that reads each request head, writes TEXT and closes.
   → (values port stop-fn)"
  (let* ((server (usocket:socket-listen "127.0.0.1" 0 :reuse-address t
                                                      :element-type '(unsigned-byte 8)))
         (port (usocket:get-local-port server))
         (acceptor
           (bt:make-thread
            (lambda ()
              (ignore-errors
               (loop (let* ((client (usocket:socket-accept server))
                            (s (usocket:socket-stream client)))
                       (ignore-errors
                        (%read-head s)
                        (write-sequence (babel:string-to-octets text :encoding :latin-1) s)
                        (finish-output s))
                       (ignore-errors (usocket:socket-close client))))))
            :name "canned origin")))
    (values port
            (lambda ()
              (ignore-errors (usocket:socket-close server))
              (ignore-errors (bt:destroy-thread acceptor))))))

(defun %crlf-lines (&rest lines)
  (format nil "~{~A~C~C~}" (loop for l in lines append (list l (code-char 13) (code-char 10)))))

(defun %body-outcome (text want-stream)
  "GET from a %CANNED-ORIGIN answering TEXT; read a streamed body to the
   end. → the body octets or the condition."
  (multiple-value-bind (port stop) (%canned-origin text)
    (unwind-protect
         (let ((backend (make-dexador-backend)))
           (handler-case
               (let ((body (response-body
                            (send backend (make-http-client backend)
                                  (make-http-request
                                   :url (format nil "http://127.0.0.1:~D/" port)
                                   :timeout 5 :force-binary t :want-stream want-stream)))))
                 (if (streamp body)
                     (with-open-stream (s body)
                       (let ((buf (make-array 200 :element-type '(unsigned-byte 8))))
                         (subseq buf 0 (read-sequence buf s))))
                     body))
             (error (e) e)))
      (funcall stop))))

(defparameter +short-length-close+
  (concatenate 'string
               (%crlf-lines "HTTP/1.1 200 OK" "Content-Length: 100" "Connection: close" "")
               "0123456789"))

(defparameter +short-length-keep-alive+
  (concatenate 'string
               (%crlf-lines "HTTP/1.1 200 OK" "Content-Length: 100" "")
               "0123456789"))

(defparameter +short-chunked+
  (concatenate 'string
               (%crlf-lines "HTTP/1.1 200 OK" "Transfer-Encoding: chunked" ""
                            "a" "0123456789" "64")
               "0123"))

(deftest-parametrize short-body-is-http-incomplete-response
    ((text want-stream)
     :ids ("length, close" "length, close, stream" "length, keep-alive"
           "length, keep-alive, stream" "chunked" "chunked, stream")
     (+short-length-close+ nil)
     (+short-length-close+ t)
     (+short-length-keep-alive+ nil)
     (+short-length-keep-alive+ t)
     (+short-chunked+ nil)
     (+short-chunked+ t))
  (testing "the origin closes before the end of the body: HTTP-INCOMPLETE-RESPONSE"
    (let ((outcome (%body-outcome text want-stream)))
      ;; WinHTTP calls a chunked body cut short an invalid server response
      ;; (ERROR 12152): a connection error, not an incomplete response.
      (ok (typep outcome #+(and (or windows win32) (not miser)) (if (search "chunked" text)
                                                                    'http-connection-error
                                                                    'http-incomplete-response)
                 #-(and (or windows win32) (not miser)) 'http-incomplete-response)
          (format nil "~A: ~A" (type-of outcome) outcome)))))

(deftest-parametrize whole-body-is-read-in-full
    ((text want-stream)
     :ids ("length" "length, stream" "chunked" "chunked, stream")
     ((concatenate 'string (%crlf-lines "HTTP/1.1 200 OK" "Content-Length: 10" "Connection: close" "")
                   "0123456789")
      nil)
     ((concatenate 'string (%crlf-lines "HTTP/1.1 200 OK" "Content-Length: 10" "Connection: close" "")
                   "0123456789")
      t)
     ((%crlf-lines "HTTP/1.1 200 OK" "Transfer-Encoding: chunked" "" "a" "0123456789" "0" "") nil)
     ((%crlf-lines "HTTP/1.1 200 OK" "Transfer-Encoding: chunked" "" "a" "0123456789" "0" "") t))
  (testing "a body that arrives whole: all of it"
    (let ((outcome (%body-outcome text want-stream)))
      (ok (equalp (%bytes "0123456789") outcome) (format nil "~S" outcome)))))

(defun %mock-body-outcome (body headers &key (method :get) (status 200))
  "SEND through a mock dexador that returns BODY, STATUS and HEADERS (a
   plist of names and values). → the response or the condition."
  (let* ((backend (make-dexador-backend))
         (*dexador-request-fn*
           (lambda (url &rest args)
             (declare (ignore args))
             (values body status (apply #'%ht headers) url))))
    (handler-case
        (send backend (make-http-client backend)
              (make-http-request :method method :url "http://127.0.0.1:9/x"))
      (error (e) e))))

(deftest-parametrize short-body-from-dexador-is-checked
    ((body headers method status want-incomplete)
     :ids ("10 of 100" "10 of 10" "HEAD" "304" "gzip coded")
     ((%bytes "0123456789") '("content-length" "100") :get 200 t)
     ((%bytes "0123456789") '("content-length" "10") :get 200 nil)
     ((%bytes "") '("content-length" "100") :head 200 nil)
     ((%bytes "") '("content-length" "100") :get 304 nil)
     ((%bytes "0123456789") '("content-length" "100" "content-encoding" "gzip") :get 200 nil))
  (testing "the body dexador returns is checked against Content-Length (WinHTTP returns it short)"
    (let ((outcome (%mock-body-outcome body headers :method method :status status)))
      (if want-incomplete
          (ok (typep outcome 'http-incomplete-response) (%describe-outcome outcome))
          (ok (typep outcome 'http-response) (%describe-outcome outcome))))))
