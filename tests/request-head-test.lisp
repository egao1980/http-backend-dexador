(in-package #:http-backend-dexador/tests)

;;; Request-head checks (#56): CR / LF / NUL in a header value, a name or
;;; method that is not an RFC 9110 token, or a space or control character
;;; in the request target is refused before dexador is called.

(defun %head-outcome (&key (method :get) (url "http://127.0.0.1:9/x") headers)
  "SEND a request through a mock dexador. → (values the response or the
   condition, how many times dexador was called)"
  (let* ((backend (make-dexador-backend))
         (calls 0)
         (*dexador-request-fn*
           (lambda (url &rest args)
             (declare (ignore args))
             (incf calls)
             (values (%bytes "ok") 200 (%ht "content-type" "text/plain") url))))
    (values (handler-case
                (send backend (make-http-client backend)
                      (make-http-request :method method :url url :headers headers))
              (error (e) e))
            calls)))

(defun %crlf-text (&rest parts)
  "PARTS joined; :cr, :lf and :nul stand for those characters."
  (format nil "~{~A~}"
          (mapcar (lambda (p)
                    (case p
                      (:cr (code-char 13))
                      (:lf (code-char 10))
                      (:nul (code-char 0))
                      (t p)))
                  parts)))

(deftest-parametrize request-head-refused
    ((method url headers)
     :ids ("value CRLF" "value LF" "value CR" "value NUL"
           "name with a space" "name with a colon" "empty name"
           "method with a space" "target with a space" "target with a tab")
     (:get "http://127.0.0.1:9/x" (list (cons "x-trace" (%crlf-text "abc" :cr :lf "X-Admin: s3cret"))))
     (:get "http://127.0.0.1:9/x" (list (cons "x-trace" (%crlf-text "abc" :lf "s3cret"))))
     (:get "http://127.0.0.1:9/x" (list (cons "x-trace" (%crlf-text "abc" :cr "s3cret"))))
     (:get "http://127.0.0.1:9/x" (list (cons "x-trace" (%crlf-text "abc" :nul "s3cret"))))
     (:get "http://127.0.0.1:9/x" (list (cons "x trace" "v")))
     (:get "http://127.0.0.1:9/x" (list (cons "x-a: b" "v")))
     (:get "http://127.0.0.1:9/x" (list (cons "" "v")))
     ("GET /evil HTTP/1.1" "http://127.0.0.1:9/x" nil)
     (:get "http://127.0.0.1:9/a b" nil)
     (:get (%crlf-text "http://127.0.0.1:9/a" (code-char 9) "b") nil))
  (testing "refused before dexador is called: HTTP-PROTOCOL-ERROR, the value not in the report"
    (multiple-value-bind (outcome calls) (%head-outcome :method method :url url :headers headers)
      (ok (typep outcome 'http-protocol-error) (%describe-outcome outcome))
      (ok (= 0 calls) (format nil "dexador called ~D times" calls))
      (ok (not (search "s3cret" (princ-to-string outcome))) (princ-to-string outcome)))))

(deftest request-head-accepted
  (testing "tokens, a value with a tab and non-ASCII text, a removed header: sent"
    (multiple-value-bind (outcome calls)
        (%head-outcome :method "PROPFIND"
                       :headers (list (cons "x-trace" (%crlf-text "a" (code-char 9) "b"))
                                      (cons "x-name" "café")
                                      (cons "x_odd!#$%&'*+.^`|~" "1")
                                      (cons "accept" nil)))
      (ok (typep outcome 'http-response) (%describe-outcome outcome))
      (ok (= 1 calls)))))

(deftest redirect-to-a-bad-target-is-refused
  (testing "a Location with a space: refused before the hop is sent"
    (%call-with-origin
     (list (list "/go" "302 Found" "Location: /a b"))
     (lambda (port log)
       (let ((res (%send-to port :get "/go")))
         (ok (typep res 'http-protocol-error) (%describe-outcome res))
         (ok (= 1 (length (car log))) (format nil "~D requests" (length (car log)))))))))
