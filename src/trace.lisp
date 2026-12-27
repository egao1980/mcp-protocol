(in-package #:mcp-protocol)

;;; 0.13.0 (#50): one telemetry span per method, on both sides and over every
;;; transport, and a log line (logger MCP-PROTOCOL) for what fails out of the
;;; caller's sight: a tool's error, an error in a notification handler, a cancel
;;; that could not be sent, a refused server/discover. Never params, results or
;;; the text of an error: they can hold the content of a request.

(defun %condition-type (condition)
  "What a log line says of CONDITION."
  (princ-to-string (type-of condition)))

(defun %call-tool-name (method params)
  "The tool a tools/call names, or NIL."
  (when (string= method "tools/call")
    (let ((name (param params "name")))
      (and (stringp name) name))))

(defun %span-name (method params)
  (format nil "~a~@[ ~a~]" method (%call-tool-name method params)))

(defun %span-attributes (method params id)
  "Names from OpenTelemetry's MCP conventions."
  (let ((tool (%call-tool-name method params))
        (version (param (param params "_meta") "io.modelcontextprotocol/protocolVersion")))
    `("mcp.method.name" ,method
      ,@(when id `("jsonrpc.request.id" ,(princ-to-string id)))
      ,@(when (stringp version) `("mcp.protocol.version" ,version))
      ,@(when tool `(,telemetry-protocol:+gen-ai-tool-name+ ,tool)))))

(defmacro %with-method-span ((method params kind id &key (parent 'telemetry-protocol:*current-span*))
                             &body body)
  "BODY in the span of one MCP method. A span keeps the type of an error, not its
text; that holds for the spans opened within BODY as well."
  `(let ((telemetry-protocol:*record-exception-messages* nil))
     (telemetry-protocol:with-span ((%span-name ,method ,params)
                                    :kind ,kind
                                    :parent ,parent
                                    :attributes (%span-attributes ,method ,params ,id))
       ,@body)))

(defun %mark-tool-error (method result)
  "RESULT; the current span says so when it is a tool's isError."
  (when (and (string= method "tools/call") (eq t (param result "isError")))
    (telemetry-protocol:set-span-attribute
     telemetry-protocol:*telemetry-backend* telemetry-protocol:*current-span*
     telemetry-protocol:+error-type+ "tool_error"))
  result)

;;; 0.13.0 (#45): W3C trace context in _meta. 2026-07-28 reserves the bare keys
;;; traceparent, tracestate and baggage for it. 2025-11-25 does not name them but
;;; allows keys without a prefix, so both eras work alike.

(defun %remote-parent (params)
  "The parent of the server's span: the trace context in PARAMS' _meta, else the
current span. The baggage there is the client's claim and is not used."
  (let ((meta (param params "_meta")))
    (or (and (hash-table-p meta)
             (values (telemetry-protocol:extract-trace-context meta)))
        telemetry-protocol:*current-span*)))

(defun %add-trace-context (client params)
  "PARAMS, its _meta with the context of the current span when CLIENT sends it."
  (let* ((send (mcp-client-trace-context client))
         (headers (and send (telemetry-protocol:inject-trace-context
                             :baggage (and (listp send) send)))))
    (when headers
      (let ((meta (or (param params "_meta")
                      (setf (gethash "_meta" params) (json-object)))))
        (loop for (key . value) in headers
              do (setf (gethash key meta) value))))
    params))
