(in-package #:mcp-protocol/tests)

(defun %echo-server ()
  (let ((server (make-instance 'mcp-protocol:mcp-server
                               :name "test-server" :version "0.1.0"
                               :instructions "dual-era fixture")))
    (mcp-protocol:register-tool
     server
     (mcp-protocol:make-mcp-tool
      "echo" :description "echo msg"
      :input-schema (mcp-protocol:json-object "type" "object")
      :handler (lambda (args)
                 (mcp-protocol:tool-result
                  (list (mcp-protocol:make-text-content
                         (or (mcp-protocol:param args "msg") "")))))))
    (mcp-protocol:register-resource
     server
     (mcp-protocol:make-mcp-resource
      "memo://hi" :name "hi" :handler (lambda (res)
                                        (declare (ignore res))
                                        "hello")))
    (mcp-protocol:register-prompt
     server
     (mcp-protocol:make-mcp-prompt "greet" :description "say hi"))
    server))

(defun %wired (&key (era :unknown))
  (let* ((server (%echo-server))
         (transport (rpc-backend-inprocess:make-inprocess-rpc-transport))
         (client (make-instance 'mcp-protocol:mcp-client
                                :transport transport
                                :era era
                                :name "test-client"
                                :version "0.1.0")))
    (mcp-protocol:serve-mcp server :transport transport)
    (values client server)))

(deftest classes-exist
  (ok (find-class 'mcp-protocol:mcp-server))
  (ok (find-class 'mcp-protocol:mcp-client))
  (ok (find-class 'mcp-protocol:mcp-backend))
  (ok (equal "2026-07-28" mcp-protocol:+mcp-protocol-version+))
  (ok (equal "2025-11-25" mcp-protocol:+mcp-legacy-protocol-version+))
  (ok (equal -32022 mcp-protocol:+mcp-error-unsupported-protocol-version+)))

(deftest local-catalog
  (let ((server (%echo-server)))
    (ok (= 1 (length (mcp-protocol:list-tools server))))
    (let ((result (mcp-protocol:call-tool server "echo"
                                          (mcp-protocol:json-object "msg" "hi"))))
      (ok (hash-table-p result))
      (ok (null (gethash "isError" result))))
    (ok (search "hello"
                (gethash "text"
                         (elt (gethash "contents"
                                       (mcp-protocol:read-resource server "memo://hi"))
                              0))))))

(deftest modern-discover-and-tools
  (multiple-value-bind (client server)
      (%wired)
    (declare (ignore server))
    (let ((disc (mcp-protocol:mcp-initialize client)))
      (ok (eq :modern (mcp-protocol:mcp-client-era client)))
      (ok (equal "complete" (gethash "resultType" disc)))
      (ok (find "2026-07-28" (coerce (gethash "supportedVersions" disc) 'list)
                :test #'string=))
      (ok (find "2025-11-25" (coerce (gethash "supportedVersions" disc) 'list)
                :test #'string=))
      (ok (equal "test-server"
                 (gethash "name"
                          (gethash "io.modelcontextprotocol/serverInfo"
                                   (gethash "_meta" disc))))))
    (let ((tools (mcp-protocol:list-tools client)))
      (ok (= 1 (length tools)))
      (ok (equal "echo" (mcp-protocol:mcp-tool-name (first tools)))))
    (let ((call (mcp-protocol:call-tool client "echo"
                                        (mcp-protocol:json-object "msg" "pong"))))
      (ok (equal "complete" (gethash "resultType" call)))
      (ok (equal "pong"
                 (gethash "text" (elt (gethash "content" call) 0)))))))

(deftest legacy-initialize-handshake
  (multiple-value-bind (client server)
      (%wired :era :legacy)
    (declare (ignore server))
    (let ((init (mcp-protocol:mcp-initialize client)))
      (ok (eq :legacy (mcp-protocol:mcp-client-era client)))
      (ok (equal "2025-11-25" (gethash "protocolVersion" init)))
      (ok (null (gethash "resultType" init)))
      (ok (equal "test-server"
                 (gethash "name" (gethash "serverInfo" init)))))
    (let ((tools (mcp-protocol:list-tools client)))
      (ok (= 1 (length tools)))
      (ok (equal "echo" (mcp-protocol:mcp-tool-name (first tools)))))
    (let ((call (mcp-protocol:call-tool client "echo"
                                        (mcp-protocol:json-object "msg" "legacy"))))
      (ok (null (gethash "resultType" call)))
      (ok (equal "legacy"
                 (gethash "text" (elt (gethash "content" call) 0)))))))

(deftest discover-fallback-invalid-params
  "FastMCP 3 rejects server/discover with -32602, not -32601."
  (let* ((server (%echo-server))
         (transport (rpc-backend-inprocess:make-inprocess-rpc-transport))
         (client (make-instance 'mcp-protocol:mcp-client
                                :transport transport
                                :era :unknown
                                :name "test-client"
                                :version "0.1.0")))
    (rpc-protocol:rpc-serve
     (lambda (method params)
       (if (string= method "server/discover")
           (error 'rpc-protocol:rpc-invalid-params
                  :message "Invalid request parameters")
           (mcp-protocol:with-mcp-errors-as-rpc-errors ()
             (mcp-protocol:dispatch-mcp-method server method params))))
     :transport transport)
    (let ((init (mcp-protocol:mcp-initialize client)))
      (ok (eq :legacy (mcp-protocol:mcp-client-era client)))
      (ok (equal "2025-11-25" (gethash "protocolVersion" init))))))

(deftest discover-fallback-to-legacy
  (let* ((server (%echo-server))
         (transport (rpc-backend-inprocess:make-inprocess-rpc-transport))
         (client (make-instance 'mcp-protocol:mcp-client
                                :transport transport
                                :era :unknown
                                :name "test-client"
                                :version "0.1.0")))
    (rpc-protocol:rpc-serve
     (lambda (method params)
       (if (string= method "server/discover")
           (error 'rpc-protocol:rpc-method-not-found)
           (mcp-protocol:with-mcp-errors-as-rpc-errors ()
             (mcp-protocol:dispatch-mcp-method server method params))))
     :transport transport)
    (let ((init (mcp-protocol:mcp-initialize client)))
      (ok (eq :legacy (mcp-protocol:mcp-client-era client)))
      (ok (equal "2025-11-25" (gethash "protocolVersion" init))))))

;;; #49: a failed connection says nothing about the server's era

(defclass flaky-transport (rpc-protocol:rpc-transport)
  ((failures :initarg :failures :initform '() :accessor flaky-failures
             :documentation "Condition designators, signalled one per call before any answer.")
   (server :initarg :server :reader flaky-server)
   (legacy :initarg :legacy :initform nil :reader flaky-legacy)
   (methods :initform '() :accessor flaky-methods)))

(defmethod rpc-protocol:backend-rpc-notify ((transport flaky-transport) method params)
  (declare (ignore params))
  (push method (flaky-methods transport))
  t)

(defmethod rpc-protocol:backend-rpc-call ((transport flaky-transport) method params
                                          &key &allow-other-keys)
  (push method (flaky-methods transport))
  (let ((failure (pop (flaky-failures transport))))
    (when failure (apply #'error failure)))
  (when (string= method (if (flaky-legacy transport) "server/discover" "initialize"))
    (error 'rpc-protocol:rpc-error :code -32601 :message "no such method"))
  (mcp-protocol:dispatch-mcp-method (flaky-server transport) method params))

(defun %flaky-client (&rest args)
  "→ (values CLIENT TRANSPORT); ARGS go to the FLAKY-TRANSPORT."
  (let ((transport (apply #'make-instance 'flaky-transport :server (%echo-server) args)))
    (values (make-instance 'mcp-protocol:mcp-client :transport transport) transport)))

(deftest-parametrize failed-connection-leaves-the-era-open
    ((failure legacy era)
     ('(rpc-protocol:rpc-transport-error :message "connection refused") nil :modern)
     ('(rpc-protocol:rpc-transport-error :message "connection refused") t :legacy)
     ('(simple-error :format-control "no route") nil :modern)
     ('(simple-error :format-control "no route") t :legacy))
  (multiple-value-bind (client transport)
      (%flaky-client :failures (list failure) :legacy legacy)
    (ok (handler-case (progn (mcp-protocol:mcp-initialize client) nil)
          (error () t)))
    (ok (equal '("server/discover") (flaky-methods transport)))
    (ok (eq :unknown (mcp-protocol:mcp-client-era client)))
    (mcp-protocol:mcp-initialize client)
    (ok (eq era (mcp-protocol:mcp-client-era client)))
    (ok (= 1 (length (mcp-protocol:list-tools client))))))

(deftest failed-fallback-leaves-the-era-open
  (let ((client (%flaky-client
                 :failures '((rpc-protocol:rpc-error :code -32602 :message "warming up")
                             (rpc-protocol:rpc-error :code -32603 :message "warming up")))))
    (ok (signals (mcp-protocol:mcp-initialize client) 'mcp-protocol:mcp-error))
    (ok (eq :unknown (mcp-protocol:mcp-client-era client)))
    (mcp-protocol:mcp-initialize client)
    (ok (eq :modern (mcp-protocol:mcp-client-era client)))))

(deftest failed-discover-of-a-modern-client
  (let ((client (%flaky-client
                 :failures '((rpc-protocol:rpc-transport-error :message "refused")))))
    (setf (mcp-protocol:mcp-client-era client) :modern)
    (ok (signals (mcp-protocol:mcp-discover client) 'mcp-protocol:mcp-error))
    (ok (eq :modern (mcp-protocol:mcp-client-era client)))))

;;; #44: a transport that says "timeout" is believed, whatever the clock says
(deftest transport-timeout-is-mcp-timeout
  (multiple-value-bind (client transport)
      (%flaky-client :failures '((rpc-protocol:rpc-timeout :message "no reply")))
    (let ((error (handler-case (mcp-protocol:list-tools client :timeout 60)
                   (error (e) e))))
      (ok (typep error 'mcp-protocol:mcp-timeout))
      (ok (typep (mcp-protocol:mcp-error-cause error) 'rpc-protocol:rpc-timeout))
      (ok (equal "notifications/cancelled" (first (flaky-methods transport)))))))

(deftest early-failure-is-no-timeout
  (multiple-value-bind (client transport)
      (%flaky-client :failures '((rpc-protocol:rpc-transport-error :message "refused")))
    (let ((error (handler-case (mcp-protocol:list-tools client :timeout 60)
                   (error (e) e))))
      (ok (typep error '(and mcp-protocol:mcp-error (not mcp-protocol:mcp-timeout))))
      (ok (equal '("tools/list") (flaky-methods transport))))))

;;; #51: the one MCP-ERROR → RPC-ERROR mapping

(defun %mapped (&rest initargs)
  "→ (code message data) of the RPC-ERROR an MCP-ERROR with INITARGS becomes."
  (handler-case
      (mcp-protocol:with-mcp-errors-as-rpc-errors ()
        (apply #'error 'mcp-protocol:mcp-error initargs))
    (rpc-protocol:rpc-error (e)
      (list (rpc-protocol:rpc-error-code e) (rpc-protocol:rpc-error-message e)
            (rpc-protocol:rpc-error-data e)))))

(deftest-parametrize mcp-error-as-rpc-error
    ((initargs expected)
     ('(:message "no" :code -32000 :data (1 2)) '(-32000 "no" (1 2)))
     ('(:message nil :code nil) '(-32603 "mcp error" nil))
     ('() '(-32603 "MCP error" nil)))
  (ok (equal expected (apply #'%mapped initargs))))

(deftest mcp-error-mapping-leaves-the-rest
  (ok (equal '(1 2) (multiple-value-list
                     (mcp-protocol:with-mcp-errors-as-rpc-errors () (values 1 2)))))
  (ok (signals (mcp-protocol:with-mcp-errors-as-rpc-errors () (error "other")) 'simple-error)))

(defun %modern-meta ()
  (mcp-protocol:json-object
   "io.modelcontextprotocol/protocolVersion" "2026-07-28"
   "io.modelcontextprotocol/clientCapabilities" (mcp-protocol:json-object)))

(deftest modern-list-is-cacheable
  "SEP-2549: tools/list (and other list/read results) need ttlMs + cacheScope."
  (multiple-value-bind (client server)
      (%wired)
    (declare (ignore client))
    (let ((raw (mcp-protocol:dispatch-mcp-method
                server "tools/list"
                (mcp-protocol:json-object "_meta" (%modern-meta)))))
      (ok (equal "complete" (gethash "resultType" raw)))
      (ok (eql mcp-protocol:+mcp-default-ttl-ms+ (gethash "ttlMs" raw)))
      (ok (equal "public" (gethash "cacheScope" raw))))))

(deftest unsupported-version-32022
  (multiple-value-bind (client server)
      (%wired :era :modern)
    (declare (ignore server))
    (setf (mcp-protocol:mcp-client-protocol-version client) "1999-01-01")
    (handler-case
        (progn
          (mcp-protocol:mcp-discover client)
          (fail "expected mcp-error"))
      (mcp-protocol:mcp-error (c)
        (ok (eql mcp-protocol:+mcp-error-unsupported-protocol-version+
                 (mcp-protocol:mcp-error-code c)))
        (ok (find "2026-07-28"
                  (coerce (mcp-protocol:param (mcp-protocol:mcp-error-data c) "supported")
                          'list)
                  :test #'string=))
        (ok (equal "1999-01-01"
                   (mcp-protocol:param (mcp-protocol:mcp-error-data c) "requested")))))))

(deftest spec-classes-and-gfs
  (ok (find-class 'mcp-protocol:mcp-resource-template))
  (ok (find-class 'mcp-protocol:mcp-sampling-request))
  (ok (find-class 'mcp-protocol:mcp-elicit-request))
  (ok (find-class 'mcp-protocol:mcp-root))
  (ok (find-class 'mcp-protocol:mcp-completion-ref))
  (ok (find-class 'mcp-protocol:mcp-log-message))
  (ok (find-class 'mcp-protocol:mcp-progress))
  (ok (find-class 'mcp-protocol:mcp-subscription))
  (ok (fboundp 'mcp-protocol:create-message))
  (ok (fboundp 'mcp-protocol:elicit))
  (ok (fboundp 'mcp-protocol:list-roots))
  (ok (fboundp 'mcp-protocol:complete))
  (ok (fboundp 'mcp-protocol:listen-subscriptions))
  (ok (fboundp 'mcp-protocol:request-sampling)))

(deftest modern-meta-required
  (multiple-value-bind (client server)
      (%wired)
    (declare (ignore client))
    (handler-case
        (progn
          (mcp-protocol:dispatch-mcp-method
           server "tools/list"
           (mcp-protocol:json-object
            "_meta" (mcp-protocol:json-object
                     "io.modelcontextprotocol/protocolVersion" "2026-07-28")))
          (fail "expected missing clientCapabilities"))
      (mcp-protocol:mcp-error (c)
        (ok (eql rpc-protocol:+invalid-params+ (mcp-protocol:mcp-error-code c)))))))

(deftest unknown-tool-is-invalid-params
  (multiple-value-bind (client server)
      (%wired)
    (declare (ignore client))
    (handler-case
        (progn
          (mcp-protocol:dispatch-mcp-method
           server "tools/call"
           (mcp-protocol:json-object
            "name" "nope"
            "_meta" (%modern-meta)))
          (fail "expected unknown tool"))
      (mcp-protocol:mcp-error (c)
        (ok (eql rpc-protocol:+invalid-params+ (mcp-protocol:mcp-error-code c))))
      (rpc-protocol:rpc-error (c)
        (ok (eql rpc-protocol:+invalid-params+ (rpc-protocol:rpc-error-code c)))))))

(deftest input-schema-validation
  (let ((server (%echo-server)))
    (mcp-protocol:register-tool
     server
     (mcp-protocol:make-mcp-tool
      "need-msg"
      :input-schema (mcp-protocol:json-object
                     "type" "object"
                     "required" (vector "msg")
                     "properties"
                     (mcp-protocol:json-object
                      "msg" (mcp-protocol:json-object "type" "string")))
      :handler (lambda (args)
                 (mcp-protocol:tool-result
                  (list (mcp-protocol:make-text-content
                         (mcp-protocol:param args "msg")))))))
    (ok (hash-table-p
         (mcp-protocol:call-tool server "need-msg"
                                 (mcp-protocol:json-object "msg" "ok"))))
    (ok (signals (mcp-protocol:call-tool server "need-msg"
                                         (mcp-protocol:json-object))
                 'mcp-protocol:mcp-error))))

(deftest argument-repair-before-validation
  (let ((server (%echo-server)) (seen nil))
    (mcp-protocol:register-tool
     server
     (mcp-protocol:make-mcp-tool
      "typed"
      :input-schema (mcp-protocol:json-object
                     "type" "object"
                     "required" (vector "expected_hash")
                     "properties"
                     (mcp-protocol:json-object
                      "expected_hash" (mcp-protocol:json-object "type" "string")
                      "dry_run" (mcp-protocol:json-object "type" "boolean")
                      "limit" (mcp-protocol:json-object "type" "integer")
                      "ratio" (mcp-protocol:json-object "type" "number")
                      "id" (mcp-protocol:json-object "type" "string")
                      "mode" (mcp-protocol:json-object "type" "boolean")))
      :handler (lambda (args)
                 (setf seen args)
                 (mcp-protocol:tool-result (list (mcp-protocol:make-text-content "ok"))))))
    (mcp-protocol:call-tool server "typed"
                            (mcp-protocol:json-object "expectedHash" "abc" "dry-run" "false"
                                                      "limit" "20" "ratio" "-1.5" "id" 3))
    (ok (equal "abc" (gethash "expected_hash" seen)))
    (ok (null (nth-value 1 (gethash "expectedHash" seen))))
    (ok (multiple-value-bind (v present) (gethash "dry_run" seen) (and present (null v))))
    (ok (eql 20 (gethash "limit" seen)))
    (ok (= -1.5d0 (gethash "ratio" seen)))
    (ok (equal "3" (gethash "id" seen)))
    ;; no single reading: left alone, so validation still rejects it
    (ok (signals (mcp-protocol:call-tool server "typed"
                                         (mcp-protocol:json-object "expected_hash" "a" "mode" "maybe"))
                 'mcp-protocol:mcp-error))
    (ok (signals (mcp-protocol:call-tool server "typed"
                                         (mcp-protocol:json-object "expected_hash" "a" "limit" "1.5"))
                 'mcp-protocol:mcp-error))))

(deftest templates-complete-listen-log
  (multiple-value-bind (client server)
      (%wired)
    (mcp-protocol:register-resource-template
     server
     (mcp-protocol:make-mcp-resource-template
      "memo://{id}" :name "memo"
      :complete (lambda (name value)
                  (declare (ignore name))
                  (list (concatenate 'string value "1")))))
    (mcp-protocol:register-prompt
     server
     (mcp-protocol:make-mcp-prompt
      "pick" :complete (lambda (name value)
                         (declare (ignore name value))
                         '("alpha" "beta"))))
    (let ((tmpls (mcp-protocol:list-resource-templates client)))
      (ok (= 1 (length tmpls)))
      (ok (equal "memo://{id}" (mcp-protocol:mcp-resource-template-uri (first tmpls)))))
    (let ((comp (mcp-protocol:complete
                 client
                 (mcp-protocol:json-object "type" "ref/prompt" "name" "pick")
                 (mcp-protocol:json-object "name" "x" "value" ""))))
      (ok (equal "alpha"
                 (elt (gethash "values" (gethash "completion" comp)) 0))))
    (let ((sub (mcp-protocol:listen-subscriptions
                client (mcp-protocol:json-object "toolsListChanged" t))))
      (ok (eq t (gethash "toolsListChanged" (gethash "notifications" sub)))))
    (ok (hash-table-p (mcp-protocol:set-log-level client "debug")))))

(deftest client-feature-handlers
  (let ((client (make-instance 'mcp-protocol:mcp-client
                               :roots (list (mcp-protocol:make-mcp-root
                                             "file:///tmp" :name "tmp"))
                               :sampling-handler
                               (lambda (params)
                                 (declare (ignore params))
                                 (mcp-protocol:json-object "role" "assistant"
                                                           "model" "test"
                                                           "content" (mcp-protocol:make-text-content "hi")))
                               :elicitation-handler
                               (lambda (params)
                                 (declare (ignore params))
                                 (mcp-protocol:json-object "action" "accept"
                                                           "content" (mcp-protocol:json-object))))))
    (ok (equal "file:///tmp"
               (gethash "uri" (elt (gethash "roots" (mcp-protocol:list-roots client)) 0))))
    (ok (equal "assistant" (gethash "role" (mcp-protocol:create-message client
                                                                        (mcp-protocol:json-object)))))
    (ok (equal "accept" (gethash "action" (mcp-protocol:elicit client
                                                               (mcp-protocol:json-object)))))))

(deftest mrtr-input-required
  (let ((server (%echo-server)))
    (mcp-protocol:register-tool
     server
     (mcp-protocol:make-mcp-tool
      "need-sample"
      :input-schema (mcp-protocol:json-object "type" "object")
      :handler (lambda (args)
                 (declare (ignore args))
                 (mcp-protocol:request-sampling (mcp-protocol:json-object)))))
    (let ((raw (mcp-protocol:dispatch-mcp-method
                server "tools/call"
                (mcp-protocol:json-object "name" "need-sample"
                                          "_meta" (%modern-meta)))))
      (ok (equal "input_required" (gethash "resultType" raw)))
      (ok (gethash "inputRequests" raw)))))

(deftest pagination-next-cursor
  (let ((server (make-instance 'mcp-protocol:mcp-server :name "page" :version "0"))
        (mcp-protocol:*mcp-page-size* 2))
    (loop for i from 0 below 3
          do (mcp-protocol:register-tool
              server
              (mcp-protocol:make-mcp-tool
               (format nil "t~d" i)
               :input-schema (mcp-protocol:json-object "type" "object")
               :handler (lambda (args) (declare (ignore args)) "x"))))
    (let ((page1 (mcp-protocol:dispatch-mcp-method
                  server "tools/list"
                  (mcp-protocol:json-object "_meta" (%modern-meta)))))
      (ok (eql 2 (length (gethash "tools" page1))))
      (ok (equal "2" (gethash "nextCursor" page1)))
      (let ((page2 (mcp-protocol:dispatch-mcp-method
                    server "tools/list"
                    (mcp-protocol:json-object
                     "cursor" (gethash "nextCursor" page1)
                     "_meta" (%modern-meta)))))
        (ok (eql 1 (length (gethash "tools" page2))))
        (ok (null (gethash "nextCursor" page2)))))))

(deftest provide-input-restart
  (let ((got (handler-bind ((mcp-protocol:mcp-input-required
                             (lambda (c)
                               (mcp-protocol:invoke-provide-input
                                (mcp-protocol:json-object "role" "assistant")
                                c))))
               (mcp-protocol:request-sampling (mcp-protocol:json-object)))))
    (ok (hash-table-p got))
    (ok (equal "assistant" (gethash "role" got)))))

;;; #47: the restarts reach through CALL-TOOL on a server

(defun %asking-server (function)
  "A server whose tool \"ask\" calls FUNCTION."
  (let ((server (make-instance 'mcp-protocol:mcp-server :name "asks" :version "0.1.0")))
    (mcp-protocol:register-tool
     server
     (mcp-protocol:make-mcp-tool
      "ask" :input-schema (mcp-protocol:json-object "type" "object")
      :handler (lambda (args)
                 (declare (ignore args))
                 (funcall function))))
    server))

(defun %call-ask (server)
  (mcp-protocol:call-tool server "ask" (mcp-protocol:json-object)))

(defun %content-text (result)
  (gethash "text" (elt (gethash "content" result) 0)))

(deftest provide-input-through-call-tool
  (let ((server (%asking-server (lambda ()
                                  (format nil "got ~a" (mcp-protocol:request-roots))))))
    (ok (equal "got roots!"
               (%content-text
                (handler-bind ((mcp-protocol:mcp-input-required
                                 (lambda (c) (mcp-protocol:invoke-provide-input "roots!" c))))
                  (%call-ask server)))))))

(deftest decline-input-through-call-tool
  (let ((server (%asking-server #'mcp-protocol:request-roots)))
    (ok (equal "input declined"
               (handler-case
                   (handler-bind ((mcp-protocol:mcp-input-required
                                    #'mcp-protocol:auto-decline-input))
                     (%call-ask server))
                 (mcp-protocol:mcp-error (e) (mcp-protocol:mcp-error-message e)))))))

(deftest unanswered-input-is-an-error
  "Nobody answers: an MCP-ERROR that names the requests, never NIL as the answer."
  (let* ((server (%asking-server #'mcp-protocol:request-roots))
         (error (handler-case (progn (%call-ask server) nil)
                  (mcp-protocol:mcp-error (e) e))))
    (ok (typep error 'mcp-protocol:mcp-error))
    (ok (eql -32603 (mcp-protocol:mcp-error-code error)))
    (ok (equal "roots/list"
               (mcp-protocol:param
                (mcp-protocol:param (mcp-protocol:param (mcp-protocol:mcp-error-data error)
                                                        "inputRequests")
                                    "roots")
                "method")))))

(deftest call-tool-keeps-the-restarts-of-an-mcp-error
  (let ((server (%asking-server
                 (lambda ()
                   (restart-case (error 'mcp-protocol:mcp-error :message "no" :code -32000)
                     (use-value (value) value))))))
    (ok (equal "fine"
               (%content-text
                (handler-bind ((mcp-protocol:mcp-error
                                 (lambda (c) (mcp-protocol:invoke-use-value "fine" c))))
                  (%call-ask server)))))))

(deftest call-tool-makes-other-errors-a-result
  (let ((result (%call-ask (%asking-server (lambda () (error "broken: ~a" 7))))))
    (ok (eq t (gethash "isError" result)))
    (ok (equal "broken: 7" (%content-text result)))))

(deftest unhandled-input-required-still-maps
  (let ((server (%echo-server)))
    (mcp-protocol:register-tool
     server
     (mcp-protocol:make-mcp-tool
      "need-sample-2"
      :input-schema (mcp-protocol:json-object "type" "object")
      :handler (lambda (args)
                 (declare (ignore args))
                 (mcp-protocol:request-sampling (mcp-protocol:json-object)))))
    (let ((raw (mcp-protocol:dispatch-mcp-method
                server "tools/call"
                (mcp-protocol:json-object "name" "need-sample-2"
                                          "_meta" (%modern-meta)))))
      (ok (equal "input_required" (gethash "resultType" raw))))))

(deftest unknown-tool-typed
  (ok (signals (mcp-protocol:call-tool (%echo-server) "nope"
                                       (mcp-protocol:json-object))
               'mcp-protocol:mcp-unknown-tool)))

(deftest unknown-tool-use-value
  (let* ((server (%echo-server))
         (echo (first (mcp-protocol:list-tools server)))
         (result (handler-bind ((mcp-protocol:mcp-unknown-tool
                                 (lambda (c)
                                   (use-value echo c))))
                   (mcp-protocol:call-tool server "nope"
                                           (mcp-protocol:json-object "msg" "via")))))
    (ok (hash-table-p result))
    (ok (null (gethash "isError" result)))))

(deftest unknown-tool-skip
  (let ((result (handler-bind ((mcp-protocol:mcp-unknown-tool
                                (lambda (c)
                                  (mcp-protocol:invoke-skip c))))
                  (mcp-protocol:call-tool (%echo-server) "nope"
                                          (mcp-protocol:json-object)))))
    (ok (eq t (gethash "isError" result)))))

(deftest tool-annotations-are-serialized
  (let* ((tool (mcp-protocol:make-mcp-tool
                "read" :handler (lambda (a) (declare (ignore a)) "ok")
                       :annotations (mcp-protocol:json-object "readOnlyHint" t)))
         (json (mcp-protocol::%tool-json tool)))
    (ok (eq t (gethash "readOnlyHint" (gethash "annotations" json))))
    (ok (null (nth-value 1 (gethash "annotations"
                                    (mcp-protocol::%tool-json
                                     (mcp-protocol:make-mcp-tool "plain" :handler #'identity)))))
        "omitted when unset")))

(deftest uri-template-matching
  (ok (equal '(("id" . "42")) (mcp-protocol:match-uri-template "memo://{id}" "memo://42")))
  (ok (null (mcp-protocol:match-uri-template "memo://{id}" "memo://a/b")))
  (ok (equal '(("path" . "src/a b.lisp"))
             (mcp-protocol:match-uri-template "src:///{+path}" "src:///src/a%20b.lisp")))
  (ok (equal '(("conn" . "swank-1"))
             (mcp-protocol:match-uri-template "repl://{conn}/output" "repl://swank-1/output")))
  (ok (null (mcp-protocol:match-uri-template "repl://{conn}/output" "repl://x/input")))
  (ok (eq t (mcp-protocol:match-uri-template "a://b" "a://b"))))

(defun %notifying-server ()
  (let* ((server (%echo-server))
         (sent '()))
    (setf (mcp-protocol:mcp-server-notifier server)
          (lambda (method params) (push (cons method params) sent)))
    (values server (lambda () (reverse sent)))))

(deftest templated-read-and-subscriptions
  (multiple-value-bind (server sent) (%notifying-server)
    (mcp-protocol:register-resource-template
     server
     (mcp-protocol:make-mcp-resource-template
      "memo://{id}/body" :name "memo" :mime-type "text/plain"
      :handler (lambda (uri vars)
                 (declare (ignore uri))
                 (format nil "memo ~A" (cdr (assoc "id" vars :test #'string=))))))
    (let* ((r (mcp-protocol:dispatch-mcp-method
               server "resources/read" (mcp-protocol:json-object "uri" "memo://7/body")))
           (c (elt (gethash "contents" r) 0)))
      (ok (equal "memo 7" (gethash "text" c)))
      (ok (equal "text/plain" (gethash "mimeType" c))))
    (ok (signals (mcp-protocol:dispatch-mcp-method
                  server "resources/read" (mcp-protocol:json-object "uri" "memo://7/other"))
                 'mcp-protocol:mcp-error))
    ;; not subscribed: nothing sent
    (ok (null (mcp-protocol:notify-resources-updated server "memo://7/body")))
    (mcp-protocol:dispatch-mcp-method server "resources/subscribe"
                                      (mcp-protocol:json-object "uri" "memo://7/body"))
    (ok (mcp-protocol:notify-resources-updated server "memo://7/body"))
    (mcp-protocol:dispatch-mcp-method server "resources/unsubscribe"
                                      (mcp-protocol:json-object "uri" "memo://7/body"))
    (ok (null (mcp-protocol:notify-resources-updated server "memo://7/body")))
    (let ((events (funcall sent)))
      (ok (= 1 (length events)))
      (ok (equal "notifications/resources/updated" (car (first events))))
      (ok (equal "memo://7/body" (gethash "uri" (cdr (first events))))))))

(deftest log-and-progress-notifications
  (multiple-value-bind (server sent) (%notifying-server)
    (mcp-protocol:mcp-log server "debug" "noise")
    (mcp-protocol:set-log-level server "warning")
    (mcp-protocol:mcp-log server "info" "dropped")
    (mcp-protocol:mcp-log server "error" "kept" :logger "test")
    ;; progress without a token is not sent
    (mcp-protocol:send-progress server 1)
    (mcp-protocol:register-tool
     server
     (mcp-protocol:make-mcp-tool
      "slow" :input-schema (mcp-protocol:json-object "type" "object")
      :handler (lambda (args)
                 (declare (ignore args))
                 (mcp-protocol:send-progress server 1 :total 2 :message "half")
                 "done")))
    (mcp-protocol:dispatch-mcp-method
     server "tools/call"
     (mcp-protocol:json-object "name" "slow" "arguments" (mcp-protocol:json-object)
                               "_meta" (mcp-protocol:json-object "progressToken" "tok-1")))
    ;; a client progress notification is not echoed back
    (mcp-protocol:dispatch-mcp-method
     server "notifications/progress" (mcp-protocol:json-object "progressToken" "x" "progress" 1))
    (let ((events (funcall sent)))
      (ok (equal '("notifications/message" "notifications/message" "notifications/progress")
                 (mapcar #'car events)))
      (ok (equal "noise" (gethash "data" (cdr (first events)))))
      (ok (equal "test" (gethash "logger" (cdr (second events)))))
      (ok (equal "tok-1" (gethash "progressToken" (cdr (third events)))))
      (ok (= 2 (gethash "total" (cdr (third events))))))))

;;; #46: a 2026-07-28 request gets the log messages its logLevel asks for

(defun %logging-server (level)
  "→ (values SERVER SENT) as %NOTIFYING-SERVER; its tool \"log\" logs once at LEVEL."
  (multiple-value-bind (server sent) (%notifying-server)
    (mcp-protocol:register-tool
     server
     (mcp-protocol:make-mcp-tool
      "log" :input-schema (mcp-protocol:json-object "type" "object")
      :handler (lambda (args)
                 (declare (ignore args))
                 (mcp-protocol:mcp-log server level "x")
                 "done")))
    (values server sent)))

(defun %call-log (server meta)
  (mcp-protocol:dispatch-mcp-method
   server "tools/call"
   (mcp-protocol:json-object "name" "log" "arguments" (mcp-protocol:json-object)
                             "_meta" (or meta :omit))))

(deftest-parametrize modern-request-log-level
    ((asked level sent-count)
     (nil "emergency" 0)
     ("error" "debug" 0)
     ("error" "warning" 0)
     ("error" "error" 1)
     ("error" "critical" 1)
     ("debug" "debug" 1))
  (multiple-value-bind (server sent) (%logging-server level)
    (let ((meta (%modern-meta)))
      (when asked
        (setf (gethash "io.modelcontextprotocol/logLevel" meta) asked))
      (%call-log server meta)
      (ok (= sent-count (length (funcall sent)))))))

(deftest modern-request-ignores-the-server-default
  (multiple-value-bind (server sent) (%logging-server "error")
    (setf (mcp-protocol:mcp-server-log-level server) "debug")
    (%call-log server (%modern-meta))
    (ok (null (funcall sent)))))

(deftest legacy-session-log-level-unchanged
  (multiple-value-bind (server sent) (%logging-server "info")
    (mcp-protocol:mcp-initialize server :protocol-version "2025-11-25")
    (%call-log server nil)
    (ok (= 1 (length (funcall sent))))
    (mcp-protocol:set-log-level server "error")
    (%call-log server nil)
    (ok (= 1 (length (funcall sent))))))

(deftest modern-session-logs-nothing-outside-a-request
  (multiple-value-bind (server sent) (%notifying-server)
    (mcp-protocol:dispatch-mcp-method
     server "server/discover" (mcp-protocol:json-object "_meta" (%modern-meta)))
    (mcp-protocol:mcp-log server "emergency" "x")
    (ok (null (funcall sent)))
    ;; a client that sends logging/setLevel all the same has asked
    (mcp-protocol:set-log-level server "error")
    (mcp-protocol:mcp-log server "error" "x")
    (ok (= 1 (length (funcall sent))))))

(deftest dynamic-notifier-wins
  (multiple-value-bind (server sent) (%notifying-server)
    (let ((local '()))
      (let ((mcp-protocol:*mcp-notifier* (lambda (m p) (declare (ignore p)) (push m local))))
        (mcp-protocol:notify-tools-list-changed server))
      (ok (equal '("notifications/tools/list_changed") local))
      (ok (null (funcall sent))))))

(deftest uri-template-utf-8-decoding
  (ok (equal '(("id" . "é ж")) (mcp-protocol:match-uri-template "memo://{id}" "memo://%C3%A9%20%D0%B6")))
  (ok (equal '(("id" . "日本")) (mcp-protocol:match-uri-template "memo://{id}" "memo://日本")))
  (ok (equal '(("id" . "é")) (mcp-protocol:match-uri-template "memo://{id}.json" "memo://%C3%A9.json")))
  (ok (equal '(("id" . "a/b")) (mcp-protocol:match-uri-template "memo://{id}" "memo://a%2Fb"))))

(deftest-parametrize uri-template-rejects-invalid-utf-8
    ((escape)
     ("%C0%AF")                         ; overlong "/"
     ("%E0%80%AF")                      ; 3-byte overlong "/"
     ("%F0%80%80%AF")                   ; 4-byte overlong "/"
     ("%C0%AE%C0%AE")                   ; overlong ".."
     ("%ED%A0%80")                      ; surrogate
     ("%F4%90%80%80")                   ; > U+10FFFF
     ("%FF")                            ; invalid lead byte
     ("%80")                            ; stray continuation
     ("%C3")                            ; truncated
     ("%G1")                            ; bad hex
     ("%2"))                            ; short escape
  (let ((c (handler-case
               (progn (mcp-protocol:match-uri-template
                       "memo://{id}" (concatenate 'string "memo://x" escape))
                      nil)
             (mcp-protocol:mcp-error (e) e))))
    (ok (typep c 'mcp-protocol:mcp-error))
    (ok (and c (eql rpc-protocol:+invalid-params+ (mcp-protocol:mcp-error-code c))))
    (ok (and c (typep (mcp-protocol:mcp-error-cause c) 'encoding-protocol:encoding-error)))))

;;; 0.6.0 (#21): every catalog client method → (values ITEMS NEXT-CURSOR) and
;;; takes :cursor, so a caller can walk all pages.
(defun %two-of-each-server ()
  (let ((server (make-instance 'mcp-protocol:mcp-server :name "two" :version "0")))
    (dolist (n '("a" "b"))
      (mcp-protocol:register-prompt server (mcp-protocol:make-mcp-prompt n))
      (mcp-protocol:register-resource
       server (mcp-protocol:make-mcp-resource (format nil "memo://~a" n) :name n))
      (mcp-protocol:register-resource-template
       server (mcp-protocol:make-mcp-resource-template (format nil "memo://~a/{id}" n)
                                                       :name n)))
    server))

(defun %two-pages (fn key)
  "FN CURSOR → (values ITEMS NEXT). → (KEYS N1 NEXT1 N2 NEXT2) over two pages."
  (multiple-value-bind (p1 c1) (funcall fn nil)
    (multiple-value-bind (p2 c2) (funcall fn c1)
      (list (mapcar key (append p1 p2)) (length p1) c1 (length p2) c2))))

(defun %catalog-page (kind client cursor)
  (ecase kind
    (:prompts (mcp-protocol:list-prompts client :cursor cursor))
    (:resources (mcp-protocol:list-resources client :cursor cursor))
    (:templates (mcp-protocol:list-resource-templates client :cursor cursor))))

(defun %catalog-key (kind item)
  (ecase kind
    (:prompts (mcp-protocol:mcp-prompt-name item))
    (:resources (mcp-protocol:mcp-resource-uri item))
    (:templates (mcp-protocol:mcp-resource-template-uri item))))

(deftest-parametrize catalog-client-pages
    ((kind expected)
     (:prompts (quote ("a" "b")))
     (:resources (quote ("memo://a" "memo://b")))
     (:templates (quote ("memo://a/{id}" "memo://b/{id}"))))
  (let* ((server (%two-of-each-server))
         (transport (rpc-backend-inprocess:make-inprocess-rpc-transport))
         (client (make-instance 'mcp-protocol:mcp-client :transport transport
                                                          :name "c" :version "0"))
         (mcp-protocol:*mcp-page-size* 1))
    (mcp-protocol:serve-mcp server :transport transport)
    (mcp-protocol:mcp-initialize client)
    (destructuring-bind (keys n1 c1 n2 c2)
        (%two-pages (lambda (cur) (%catalog-page kind client cur))
                    (lambda (item) (%catalog-key kind item)))
      (ok (eql 1 n1))
      (ok (stringp c1))
      (ok (eql 1 n2))
      (ok (null c2))
      (ok (equal expected (sort keys #'string<))))))

;;; 0.6.0 (#22): the server's serverInfo joins a tool's own result _meta.
(deftest tools-call-keeps-tool-meta
  (multiple-value-bind (client server) (%wired)
    (let ((app-meta (mcp-protocol:json-object "x.example/marker" "kept")))
      (mcp-protocol:register-tool
       server
       (mcp-protocol:make-mcp-tool
        "meta" :input-schema (mcp-protocol:json-object "type" "object")
        :handler (lambda (args)
                   (declare (ignore args))
                   (let ((r (mcp-protocol:tool-result
                             (list (mcp-protocol:make-text-content "m")))))
                     (setf (gethash "_meta" r) app-meta)
                     r))))
      (mcp-protocol:mcp-initialize client)
      (let ((meta (gethash "_meta" (mcp-protocol:call-tool client "meta"
                                                           (mcp-protocol:json-object)))))
        (ok (equal "kept" (gethash "x.example/marker" meta)))
        (ok (equal "test-server"
                   (gethash "name" (gethash "io.modelcontextprotocol/serverInfo" meta)))))
      ;; the handler's own object is not written to
      (ok (null (gethash "io.modelcontextprotocol/serverInfo" app-meta))))))

;;; #40: image and audio content blocks

(defun %octets (&rest octets)
  (make-array (length octets) :element-type '(unsigned-byte 8) :initial-contents octets))

(deftest media-content-blocks
  (flet ((field (block key) (gethash key block)))
    (loop for (make type mime) in (list (list #'mcp-protocol:make-image-content "image" "image/png")
                                        (list #'mcp-protocol:make-audio-content "audio" "audio/wav"))
          for block = (funcall make (%octets 137 80 78 255) mime)
          do (testing type
               (ok (equal type (field block "type")))
               (ok (equal mime (field block "mimeType")))
               (ok (equal "iVBO/w==" (field block "data")) "octets become padded base64")
               (ok (= 3 (hash-table-count block)) "no annotations key unless given")))
    (testing "a base64 string is taken as it is"
      (ok (equal "iVBO/w==" (field (mcp-protocol:make-image-content "iVBO/w==" "image/png") "data"))))
    (testing "octets in a vector of any element type"
      (ok (equal "iVBO/w==" (field (mcp-protocol:make-image-content (vector 137 80 78 255) "image/png")
                                   "data"))))
    (testing "annotations"
      (let ((given (field (mcp-protocol:make-image-content
                           "" "image/png"
                           :annotations (mcp-protocol:make-mcp-annotations :audience '("user")
                                                                           :priority 0.5))
                          "annotations")))
        (ok (equalp #("user") (field given "audience")))
        (ok (= 0.5 (field given "priority")))
        (ok (= 2 (hash-table-count given))))
      (let ((object (mcp-protocol:json-object "priority" 1)))
        (ok (eq object (field (mcp-protocol:make-image-content "" "image/png" :annotations object)
                              "annotations")))))
    (testing "what is neither octets nor a string is refused"
      (ok (signals (mcp-protocol:make-image-content nil "image/png") 'type-error))
      (ok (signals (mcp-protocol:make-image-content (vector 1 256) "image/png") 'type-error))
      (ok (signals (mcp-protocol:make-image-content "" nil) 'type-error)))
    (testing "a tool may return a list of them"
      (let ((server (make-instance 'mcp-protocol:mcp-server)))
        (mcp-protocol:register-tool
         server (mcp-protocol:make-mcp-tool
                 "shot" :handler (lambda (args)
                                   (declare (ignore args))
                                   (list (mcp-protocol:make-text-content "a shot")
                                         (mcp-protocol:make-image-content (%octets 1 2 3) "image/png")))))
        (let ((blocks (coerce (field (mcp-protocol:call-tool server "shot" (mcp-protocol:json-object))
                                     "content")
                              'list)))
          (ok (equal '("text" "image") (mapcar (lambda (b) (field b "type")) blocks)))
          (ok (equal "AQID" (field (second blocks) "data"))))))))
