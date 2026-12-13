;;;; #50: client and request headers merge as requests merges them
;;;; (http-protocol MERGE-HEADERS): a request header replaces the client one
;;;; of the same name, a NIL value sends none (not dexador's own User-Agent).
;;;; Reference: fixtures/user-agent-python.sexp (requests), from
;;;; fixtures/user-agent-python.py. Loopback only.

(in-package #:http-backend-dexador/tests)

(defun %ua-fixture ()
  (with-open-file (in (asdf:system-relative-pathname
                       "http-backend-dexador" "tests/fixtures/user-agent-python.sexp"))
    (let ((*read-eval* nil)
          (*package* (find-package '#:http-backend-dexador/tests)))
      (read in))))

(defun %ua-headers (ua)
  "Header alist for a fixture UA cell: :ABSENT → none, NIL → NIL value."
  (if (eq ua :absent) nil (list (cons "User-Agent" ua))))

(defun %header-values (head name)
  "Every value of header NAME in the request HEAD (a string), in order."
  (let ((crlf (format nil "~C~C" #\Return #\Newline)))
    (loop for start = 0 then (+ end 2)
          for end = (search crlf head :start2 start)
          while end
          for line = (subseq head start end)
          for colon = (position #\: line)
          when (and colon (string-equal name (subseq line 0 colon)))
            collect (string-trim '(#\Space #\Tab) (subseq line (1+ colon))))))

(defun %head-sent (client-headers request-headers)
  "The request head a loopback origin gets for a GET through dexador."
  (multiple-value-bind (port stop log) (%recording-origin)
    (let ((backend (make-dexador-backend)))
      (unwind-protect
           (send backend (make-http-client backend :headers client-headers)
                 (make-http-request :method :get
                                    :url (format nil "http://127.0.0.1:~D/ua" port)
                                    :headers request-headers
                                    :timeout 10))
        (funcall stop))
      (car (car (last (car log)))))))

(deftest user-agent-python-parity
  (testing "User-Agent on the wire, as requests sends it: N of 7 agree"
    (let ((agree 0)
          (cases (getf (%ua-fixture) :cases)))
      (loop for (name client-ua request-ua sent) in cases
            for got = (%header-values (%head-sent (%ua-headers client-ua)
                                                  (%ua-headers request-ua))
                                      "user-agent")
            for want = (if (equal sent '(:default))
                           (list *default-user-agent*)
                           sent)
            do (ok (equal want got) (format nil "~(~A~): ~S" name got))
               (when (equal want got) (incf agree)))
      (ok (= 7 (length cases)))
      (ok (= agree (length cases))))))

(deftest request-header-replaces-client-header
  (let ((head (%head-sent '(("X-Tag" . "client") ("Accept" . "a/b"))
                          '(("x-tag" . "request") ("accept" . nil)))))
    (testing "same name: the request value, once"
      (ok (equal '("request") (%header-values head "x-tag"))))
    (testing "NIL removes the client header; dexador sends none of its own"
      (ok (null (%header-values head "accept"))))))
