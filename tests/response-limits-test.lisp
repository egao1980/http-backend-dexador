(in-package #:http-backend-dexador/tests)

;;; Response size limits (#59): the client's :DEFAULTS keys and their
;;; specials (http-protocol 0.8.0) → HTTP-RESPONSE-TOO-LARGE. Small inputs
;;; only: a 50 MB declaration against a 1000-octet cap, a 256 KiB gzip bomb.

(defun %latin-1 (octets)
  (map 'string #'code-char octets))

(defun %gzip-zeros (n)
  (encode-content-coding :gzip (make-array n :element-type '(unsigned-byte 8)
                                             :initial-element 0)))

(defun %limited-outcome (text defaults &key want-stream)
  "GET from a %CANNED-ORIGIN answering TEXT, with a client whose :DEFAULTS
   are DEFAULTS; a streamed body is read to the end. → the body octets or
   the condition."
  (multiple-value-bind (port stop) (%canned-origin text)
    (unwind-protect
         (let ((backend (make-dexador-backend)))
           (handler-case
               (let ((body (response-body
                            (send backend (make-http-client backend :defaults defaults)
                                  (make-http-request
                                   :url (format nil "http://127.0.0.1:~D/" port)
                                   :timeout 5 :force-binary t :want-stream want-stream)))))
                 (if (streamp body)
                     (with-open-stream (s body) (slurp-octets s))
                     body))
             (error (e) e)))
      (funcall stop))))

(defun %over-p (outcome name limit)
  (and (typep outcome 'http-response-too-large)
       (eq name (http-response-too-large-limit-name outcome))
       (eql limit (http-response-too-large-limit outcome))))

(defun %gzip-response (n &optional (coding "gzip"))
  (let ((body (%gzip-zeros n)))
    (concatenate 'string
                 (%crlf-lines "HTTP/1.1 200 OK" (format nil "Content-Encoding: ~A" coding)
                              (format nil "Content-Length: ~D" (length body)) "Connection: close" "")
                 (%latin-1 body))))

(deftest response-head-limit
  #+(and (or windows win32) (not miser))
  (skip "WinHTTP reads the head")
  #-(and (or windows win32) (not miser))
  (let ((endless (concatenate 'string "HTTP/1.1 200 OK" (%crlf-lines "")
                              "X-Long: " (make-string 20000 :initial-element #\x))))
    (let ((outcome (%limited-outcome endless '(:max-response-header-octets 8192))))
      (ok (%over-p outcome :max-response-header-octets 8192) (format nil "got ~A" outcome)))
    (ok (equalp (coerce-to-octets "0123456789")
                (%limited-outcome (concatenate 'string
                                               (%crlf-lines "HTTP/1.1 200 OK" "Content-Length: 10"
                                                            "Connection: close" "")
                                               "0123456789")
                                  '(:max-response-header-octets 8192)))
        "a head under it")))

(deftest response-body-limit
  #+(and (or windows win32) (not miser))
  (skip "WinHTTP reads the body")
  #-(and (or windows win32) (not miser))
  (progn
    (testing "a declared Content-Length over the limit: refused before it is allocated"
      (let* ((before #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0)
             (outcome (%limited-outcome
                       (%crlf-lines "HTTP/1.1 200 OK" "Content-Length: 50000000" "Connection: close" "")
                       '(:max-response-body-octets 1000)))
             (consed (- #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0 before)))
        (ok (%over-p outcome :max-response-body-octets 1000) (format nil "got ~A" outcome))
        (ok (< consed 20000000) (format nil "~:D octets consed" consed))))
    (testing "a chunked body over the limit"
      (let ((chunk (format nil "3e8~C~C~A~C~C" #\Return #\Newline
                           (make-string 1000 :initial-element #\a) #\Return #\Newline)))
        (ok (%over-p (%limited-outcome
                      (concatenate 'string
                                   (%crlf-lines "HTTP/1.1 200 OK" "Transfer-Encoding: chunked"
                                                "Connection: close" "")
                                   chunk chunk chunk (%crlf-lines "0" ""))
                      '(:max-response-body-octets 1000))
                     :max-response-body-octets 1000))))
    (testing "the special is the default"
      (let ((*max-response-body-octets* 1000))
        (ok (%over-p (%limited-outcome
                      (%crlf-lines "HTTP/1.1 200 OK" "Content-Length: 50000000" "Connection: close" "")
                      '())
                     :max-response-body-octets 1000))))
    (testing ":want-stream t: no body limit"
      (ok (= 3000 (length (%limited-outcome
                           (concatenate 'string
                                        (%crlf-lines "HTTP/1.1 200 OK" "Content-Length: 3000"
                                                     "Connection: close" "")
                                        (make-string 3000 :initial-element #\a))
                           '(:max-response-body-octets 1000)
                           :want-stream t)))))))

(deftest decoded-body-limit
  (if (not (content-coding-supported-p :gzip))
      (skip "no gzip content coding in this image")
      (progn
        (ok (%over-p (%limited-outcome (%gzip-response (* 256 1024))
                                       '(:max-response-body-octets 1000))
                     :max-response-body-octets 1000)
            "289 octets that inflate to 256 KiB")
        (ok (= (* 256 1024) (length (%limited-outcome (%gzip-response (* 256 1024))
                                                      '(:max-response-body-octets nil))))
            "NIL: no limit"))))

(deftest stacked-codings-limit
  (let ((outcome (%limited-outcome (%gzip-response 100 "identity, identity, identity")
                                   '(:max-content-codings 2))))
    (ok (%over-p outcome :max-content-codings 2) (format nil "got ~A" outcome))))
