;;;; #43: LISTEN on a streamed keep-alive body (chunked or Content-Length).
;;;; dexador's keep-alive streams have no STREAM-LISTEN: http-protocol's
;;;; live refill (compression-protocol STREAM-READ-AVAILABLE) failed with
;;;; NO-APPLICABLE-METHOD on the first read. LISTEN must also never block
;;;; while the origin holds back the rest of the body (SSE).

(in-package #:http-backend-dexador/tests)

(defun %crlf (&rest parts)
  (format nil "~{~A~^~C~C~}"
          (loop for (p . more) on parts
                collect p
                when more collect #\Return and collect #\Newline)))

(defun %held-back-server (framing first rest)
  "Loopback origin for one keep-alive request: answers 200 with FIRST,
   then waits until released, then sends REST. FRAMING is :chunked (one
   chunk each), :chunked-close (same, Connection: close) or :length.
   → (values port thread release)."
  (let* ((server (usocket:socket-listen "127.0.0.1" 0
                                        :reuse-address t
                                        :element-type '(unsigned-byte 8)))
         (port (usocket:get-local-port server))
         (release (list nil))
         (crlf (%crlf "" ""))
         (thread
           (bt:make-thread
            (lambda ()
              (handler-case
                  (unwind-protect
                       (let* ((client (usocket:socket-accept server))
                              (stream (usocket:socket-stream client)))
                         (flet ((put (s)
                                  (write-sequence (%bytes s) stream)
                                  (finish-output stream))
                                (chunk (s)
                                  (format nil "~X~A~A~A" (length s) crlf s crlf)))
                           (unwind-protect
                                (progn
                                  (%read-request-head stream)
                                  (put (concatenate
                                        'string
                                        (%crlf "HTTP/1.1 200 OK"
                                               "Content-Type: text/event-stream"
                                               (if (eq framing :length)
                                                   (format nil "Content-Length: ~D"
                                                           (+ (length first) (length rest)))
                                                   "Transfer-Encoding: chunked")
                                               (if (eq framing :chunked-close)
                                                   "Connection: close"
                                                   "Connection: keep-alive")
                                               "" "")
                                        (if (eq framing :length) first (chunk first))))
                                  (loop repeat 100 until (car release) do (sleep 0.05))
                                  (put (if (eq framing :length)
                                           rest
                                           (concatenate 'string (chunk rest) "0" crlf crlf))))
                             (ignore-errors (close stream))
                             (ignore-errors (usocket:socket-close client)))))
                    (usocket:socket-close server))
                (error () nil)))
            :name "http-backend-dexador held-back origin")))
    (values port thread release)))

(defun %read-n (stream n)
  (let ((buf (make-array n :element-type '(unsigned-byte 8))))
    (subseq buf 0 (read-sequence buf stream))))

(defun %listen-run (framing)
  "Stream a FRAMING body held back after its first event.
   → plist of what the reader saw, or (:error condition)."
  (let ((first (format nil "data: one~%~%"))
        (rest (format nil "data: two~%~%")))
    (multiple-value-bind (port thread release) (%held-back-server framing first rest)
      (unwind-protect
           (handler-case
               (let* ((*http-stream-buffer-size* 4) ; small refills: the wire keeps octets
                      (backend (make-dexador-backend))
                      (client (make-http-client backend))
                      (res (send backend client
                                 (make-http-request
                                  :url (format nil "http://127.0.0.1:~D/events" port)
                                  :timeout '(:read 10) :want-stream t)))
                      (body (response-body res))
                      (wire (buffered-stream-source body))
                      (start (get-internal-real-time)))
                 (unwind-protect
                      (list :wire-type (type-of wire)
                            :first-byte (read-byte body)
                            :wire-listen-mid-event (listen wire)
                            :first-event (%read-n body (1- (length first)))
                            :listen-held (listen body)
                            :listen-held-wire (listen wire)
                            :held-seconds (%seconds-since start)
                            :rest (progn (setf (car release) t)
                                         (%read-n body (length rest)))
                            :eof (read-byte body nil :eof)
                            :listen-eof (listen body))
                   (close body)))
             (error (e) (list :error e)))
        (%finish-server port thread release)))))

(deftest streamed-keep-alive-body-listens
  #+(and (or windows win32) (not miser)) (skip "Windows: dexador runs over WinHTTP")
  #-(and (or windows win32) (not miser))
  (dolist (framing '(:chunked :chunked-close :length))
    (testing (format nil "~(~A~) body, origin holds back the second event" framing)
      (let ((r (%listen-run framing)))
        (ok (null (getf r :error)) (format nil "no error: ~A" (getf r :error)))
        (unless (getf r :error)
          (ok (eql (char-code #\d) (getf r :first-byte)) "first octet")
          (ok (getf r :wire-listen-mid-event)
              (format nil "LISTEN on the ~(~A~) is true mid-event" (getf r :wire-type)))
          (ok (equalp (%bytes (format nil "ata: one~%~%")) (getf r :first-event))
              "the first event arrives while the origin waits")
          (ok (null (getf r :listen-held)) "LISTEN is false while the origin waits")
          (ok (null (getf r :listen-held-wire)) "so is the backend stream's")
          (ok (< (getf r :held-seconds) 2)
              (format nil "and nothing blocked (~,2F s)" (getf r :held-seconds)))
          (ok (equalp (%bytes (format nil "data: two~%~%")) (getf r :rest)) "second event")
          (ok (eq :eof (getf r :eof)) "then EOF")
          (ok (null (getf r :listen-eof)) "LISTEN is false at EOF"))))))
