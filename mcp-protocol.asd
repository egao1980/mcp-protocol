(defsystem "mcp-protocol"
  :version "0.13.1"
  :description "CLOS MCP client/server protocol (2026-07-28 + 2025-11-25 dual-era)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "rpc-protocol" "0.4.0")     ; 0.13.0 (#44, #49): RPC-TIMEOUT, RPC-TRANSPORT-ERROR
               "schema-protocol"
               (:version "schema-protocol-json" "0.1.1")
               (:version "encoding-protocol" "0.3.0")
               ;; 0.7.1 (#26): atomic request ids on every Lisp
               (:version "atomic-protocol" "0.1.2")
               ;; 0.8.0 (#31): the server lock
               (:version "concurrency-protocol" "0.1.0")
               ;; 0.12.0 (#25): the cancel token of a running request
               (:version "event-protocol" "0.10.0")
               ;; 0.13.0 (#45, #50): a span per method, its context in _meta; what fails unseen
               (:version "log-protocol" "0.4.0")
               (:version "telemetry-protocol" "0.9.0"))
  :properties (:cl-repo (:ci (:with ("dissect"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "types")
               ;; 0.13.0 (#50)
               (:file "trace")
               (:file "features")
               (:file "protocol")
               ;; 0.4.0 (#14)
               (:file "client")
               ;; 0.5.0 (H3e-2b)
               (:file "host"))
  :in-order-to ((test-op (test-op "mcp-protocol/tests"))))

(defsystem "mcp-protocol/tests"
  :depends-on ("mcp-protocol" "rpc-backend-inprocess"
               ;; 0.4.0 (#14): the client over a real transport (in-memory pipes)
               (:version "rpc-backend-stdio" "0.3.2") "rpc-protocol-json" "bordeaux-threads"
               "concurrency-protocol" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "protocol-test")
               ;; 0.4.0 (#14)
               (:file "client-test")
               ;; 0.5.0 (H3e-2b)
               (:file "host-test")
               ;; 0.7.0 (#19)
               (:file "retry-test")
               (:file "counter-test")
               ;; 0.8.0 (#30, #31, #32)
               (:file "hardening-test")
               ;; 0.9.0 (#34)
               (:file "sampling-readers-test")
               (:file "cancel-test")
               ;; 0.13.0 (#45, #50)
               (:file "trace-test")
               ;; 0.13.0 (#39)
               (:file "client-info-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
