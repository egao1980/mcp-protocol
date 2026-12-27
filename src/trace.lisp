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

(defmacro %with-method-span ((method params kind id) &body body)
  "BODY in the span of one MCP method. A span keeps the type of an error, not its
text; that holds for the spans opened within BODY as well."
  `(let ((telemetry-protocol:*record-exception-messages* nil))
     (telemetry-protocol:with-span ((%span-name ,method ,params)
                                    :kind ,kind
                                    :attributes (%span-attributes ,method ,params ,id))
       ,@body)))

(defun %mark-tool-error (method result)
  "RESULT; the current span says so when it is a tool's isError."
  (when (and (string= method "tools/call") (eq t (param result "isError")))
    (telemetry-protocol:set-span-attribute
     telemetry-protocol:*telemetry-backend* telemetry-protocol:*current-span*
     telemetry-protocol:+error-type+ "tool_error"))
  result)
