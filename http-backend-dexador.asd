(defsystem "http-backend-dexador"
  :version "0.3.4"
  :description "dexador sync backend for http-protocol"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on (
               ;; 0.8.0: http-response-too-large, client-response-limit, capped decode (#59)
               (:version "http-protocol" "0.8.0")
               ;; egao1980/dexador fork: absolute-form to an HTTP proxy (0.9.16.1, #23),
               ;; non-blocking LISTEN on body streams (0.9.16.2, #45), refused
               ;; CONNECT, no resend on a read timeout, NIL Content-Type (0.9.16.3), a failed
               ;; request's stream abort-closed so a TLS shutdown error does not
               ;; replace a read timeout (0.9.16.4).
               ;; A body cut short signals END-OF-FILE, not padded or cut (0.9.16.6, #58).
               ;; Response size limits, RESPONSE-TOO-LARGE (0.9.16.7, #59).
               (:version "dexador" "0.9.16.8")
               ;; its socket conditions map to http-connection-error (#22)
               "usocket"
               (:version "io-socket" "0.12.0")
               "bordeaux-threads" "trivial-gray-streams"
               ;; off Windows dexador talks TLS through cl+ssl; the backend binds
               ;; its *default-unwrap-stream-p* (on Windows dexador uses WinHTTP)
               (:feature (:or (:not (:or :windows :win32)) :miser) "cl+ssl")
               ;; cl-stack-ssl:cl+ssl-error, the exported type of cl+ssl's conditions (#57)
               (:feature (:or (:not (:or :windows :win32)) :miser) (:version "cl-stack-ssl" "3.5.9.16"))
               ;; dexador's cookie jars: a call SEND may give up on gets a copy (#29)
               "cl-cookie"
               "babel" "quri"
               ;; gzip / deflate, br and zstd: loaded with this system, never at
               ;; run time, so http-protocol's content-coding probe sees them and
               ;; Accept-Encoding offers them (#66). Their natives are optional:
               ;; absent, the coding is left out of Accept-Encoding.
               (:version "http-encoding-chipz" "0.1.2")
               (:version "http-encoding-brotli" "0.1.2")
               (:version "http-encoding-zstd" "0.1.2"))
  :properties
  (:cl-repo
   (:ci (:with ("cl-stack-ssl")
         :load-before-test ("cl+ssl" "cl-stack-ssl")
         :record-versions (("cl-stack-ssl" . "CL_STACK_SSL_VERSION")))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "backend"))
  :in-order-to ((test-op (test-op "http-backend-dexador/tests"))))

(defsystem "http-backend-dexador/tests"
  :depends-on ("http-backend-dexador" "cl+ssl" "usocket" "bordeaux-threads" "babel" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "backend-test")
               (:file "proxy-timeout-test")
               (:file "timeout-proxy-edge-test")
               (:file "pooled-timeout-test")
               (:file "pool-verify-test")
               (:file "stream-timeout-test")
               (:file "proxy-form-test")
               (:file "stream-pool-test")
               (:file "redirect-timeout-test")
               (:file "https-proxy-test")
               (:file "proxy-live-test")
               (:file "request-body-test")
               (:file "redirect-history-test")
               (:file "listen-test")
               (:file "transport-errors-test")
               (:file "user-agent-test")
               (:file "request-head-test")
               (:file "short-body-test")
               (:file "response-limits-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
