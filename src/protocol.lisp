(in-package #:mcp-protocol)

;;; Dual-era MCP. JSON-RPC is rpc-protocol — do not invent a second codec.
;;;
;;; Modern (2026-07-28+): stateless. Per-request _meta, server/discover,
;;; resultType. No initialize / Mcp-Session-Id.
;;; Legacy (2025-11-25): initialize + notifications/initialized.

(defun %ensure-backend (&optional (backend *mcp-backend*))
  (or backend
      (restart-case
          (error 'mcp-missing-backend
                 :message "*mcp-backend* is nil — load an mcp-backend-*")
        (use-value (value)
          :report "Use a supplied MCP-BACKEND"
          value))))

(defun %client-transport (client)
  (or (mcp-client-transport client)
      rpc-protocol:*rpc-transport*
      (error 'mcp-error :message "mcp-client has no RPC transport")))

(defun modern-protocol-version-p (ver)
  "True when VER (a version string, or NIL) is 2026-07-28 or later: the stateless
era, whose requests name their version in _meta and, over HTTP, in the headers."
  (and (stringp ver) (string>= ver +mcp-protocol-version+) t))

(defun %client-meta (client)
  (json-object "io.modelcontextprotocol/protocolVersion"
               (mcp-client-protocol-version client)
               "io.modelcontextprotocol/clientInfo"
               (json-object "name" (mcp-peer-name client)
                            "version" (mcp-peer-version client))
               "io.modelcontextprotocol/clientCapabilities"
               (%client-capabilities client)
               "io.modelcontextprotocol/logLevel"
               (or (mcp-client-log-level client)
                   (and (mcp-client-log-handler client) (first *mcp-log-levels*))
                   :omit)))

(defun %ensure-params (params)
  (cond
    ((hash-table-p params) params)
    ((null params) (json-object))
    (t (json-object))))

(defun %with-client-meta (client params)
  (let ((params (%ensure-params params)))
    (setf (gethash "_meta" params) (%client-meta client))
    params))

(defun %modern-wire-p (client method)
  (or (eq (mcp-client-era client) :modern)
      (string= method "server/discover")))

(defun mcp-client-request-counter (client)
  "How many client-chosen request ids CLIENT has drawn (the last N in \"mcp-N\")."
  (stack-atomic:atomic-integer-value (%mcp-client-request-counter-cell client)))

(defun %next-client-request-id (client)
  "0.4.0 (#14): the next client-chosen request id \"mcp-N\", N from 1.
0.7.1 (#26): drawn with atomic-protocol, so concurrent calls on one client get
distinct ids on every Lisp."
  (format nil "mcp-~d"
          (stack-atomic:atomic-integer-incf (%mcp-client-request-counter-cell client))))

(defun %timed-out-p (start timeout)
  "True when at least TIMEOUT seconds passed since internal real time START.
Compared in internal time units, rounded down, so a transport that waited
ROUND(TIMEOUT * units) from a later start always counts as timed out."
  (>= (- (get-internal-real-time) start)
      (floor (* timeout internal-time-units-per-second))))

(defun %rpc-call (client method params &key timeout)
  "Send request METHOD through rpc-protocol, in a :CLIENT span; an RPC-ERROR becomes
an MCP-ERROR.
0.4.0 (#14): with TIMEOUT (seconds), the id is a client-chosen \"mcp-N\"; when
the call fails with an RPC-TIMEOUT, or with any RPC-ERROR after at least TIMEOUT
seconds, the request is cancelled (notifications/cancelled, reason \"timeout\"; a
failed notify is only logged) and MCP-TIMEOUT is signalled instead. The id and
clock are taken inside the RETRY restart, so a RETRY sends a fresh request.
Without TIMEOUT the transport chooses the id, as in 0.3."
  (when timeout
    (check-type timeout (real (0))))
  (with-mcp-restarts
    (let ((params (if (%modern-wire-p client method)
                      (%with-client-meta client params)
                      (%ensure-params params)))
          (id (and timeout (%next-client-request-id client)))
          (start (get-internal-real-time)))
      (%with-method-span (method params :client id)
                         (handler-case
                             (rpc-protocol:rpc-call method (%add-trace-context client params)
                                                    :transport (%client-transport client)
                                                    :timeout timeout :id id)
                           (rpc-protocol:rpc-error (c)
                             (cond
                               ((and timeout (or (typep c 'rpc-protocol:rpc-timeout)
                                                 ;; a transport that does not name its timeouts
                                                 (%timed-out-p start timeout)))
                                ;; The rule: a notify failure while cancelling is not signalled
                                ;; (the peer may be gone); the timeout is what the caller must see.
                                (handler-case (mcp-cancel client :request-id id :reason "timeout")
                                  (error (e)
                                    (log-protocol:warn "cancel of a timed-out request not sent"
                                                       :method method :id id :condition (%condition-type e))))
                                (error 'mcp-timeout
                                       :method method :seconds timeout :request-id id
                                       :message (format nil "~a timed out after ~a s" method timeout)
                                       :data (rpc-protocol:rpc-error-data c)
                                       :cause c))
                               (t
                                (error 'mcp-error
                                       :message (rpc-protocol:rpc-error-message c)
                                       :code (rpc-protocol:rpc-error-code c)
                                       :data (rpc-protocol:rpc-error-data c)
                                       :cause c)))))))))

(defun %rpc-notify (client method params)
  (with-mcp-restarts
    (%with-method-span (method params :client nil)
                       (handler-case
                           (rpc-protocol:rpc-notify method (%ensure-params params)
                                                    :transport (%client-transport client))
                         (rpc-protocol:rpc-error (c)
                           (error 'mcp-error
                                  :message (rpc-protocol:rpc-error-message c)
                                  :code (rpc-protocol:rpc-error-code c)
                                  :data (rpc-protocol:rpc-error-data c)
                                  :cause c))))))

(defun make-text-content (text)
  (json-object "type" "text" "text" (if (stringp text) text (princ-to-string text))))

(defun %annotations-json (annotations)
  "ANNOTATIONS (an MCP-ANNOTATIONS, or a JSON object taken as it is) as JSON."
  (etypecase annotations
    (hash-table annotations)
    (mcp-annotations
     (let ((object (json-object)))
       (flet ((add (key value)
                (when value (setf (gethash key object) value))))
         (add "audience" (coerce (mcp-annotations-audience annotations) 'simple-vector))
         (add "priority" (mcp-annotations-priority annotations))
         (add "lastModified" (mcp-annotations-last-modified annotations)))
       object))))

(defun %octets (data)
  "DATA, a vector, as a simple vector of octets, or a TYPE-ERROR."
  (map '(simple-array (unsigned-byte 8) (*))
       ;; ABCL's COERCE takes 256 without an error
       (lambda (octet) (check-type octet (unsigned-byte 8)) octet)
       data))

(defun %media-content (type data mime-type annotations)
  (check-type data vector)
  (check-type mime-type string)
  (let ((block (json-object "type" type
                            "data" (if (stringp data)
                                       data
                                       (encoding-protocol:encode
                                        (%octets data)
                                        :encoding :base64))
                            "mimeType" mime-type)))
    (when annotations
      (setf (gethash "annotations" block) (%annotations-json annotations)))
    block))

(defun make-image-content (data mime-type &key annotations)
  "An image content block for a tool result, prompt or sampling message. DATA is
a vector of octets, or a string that is base64 already. ANNOTATIONS: an
MCP-ANNOTATIONS or a JSON object."
  (%media-content "image" data mime-type annotations))

(defun make-audio-content (data mime-type &key annotations)
  "An audio content block; arguments as MAKE-IMAGE-CONTENT."
  (%media-content "audio" data mime-type annotations))

(defun tool-result (content &key is-error)
  (json-object "content" (if (listp content) (coerce content 'vector) content)
               "isError" (if is-error t :omit)))

(defun %coerce-tool-result (value)
  (cond
    ((hash-table-p value) value)
    ((stringp value) (tool-result (list (make-text-content value))))
    ((and (listp value) (every #'hash-table-p value))
     (tool-result value))
    (t (tool-result (list (make-text-content value))))))

(defun %tool-json (tool)
  (json-object "name" (mcp-tool-name tool)
               "title" (or (mcp-tool-title tool) :omit)
               "description" (mcp-tool-description tool)
               "inputSchema" (or (mcp-tool-input-schema tool)
                                 (json-object "type" "object"))
               "outputSchema" (or (mcp-tool-output-schema tool) :omit)
               ;; ToolAnnotations (readOnlyHint, destructiveHint, idempotentHint,
               ;; openWorldHint, title): a JSON object passed through as given.
               "annotations" (or (mcp-tool-annotations tool) :omit)
               ;; 0.4.0 (#14, given): icons and _meta go out as given.
               "icons" (or (mcp-tool-icons tool) :omit)
               "_meta" (or (mcp-tool-meta tool) :omit)))

(defun %resource-json (res)
  (json-object "uri" (mcp-resource-uri res)
               "name" (or (mcp-resource-name res) (mcp-resource-uri res))
               "description" (mcp-resource-description res)
               "mimeType" (mcp-resource-mime-type res)))

(defun %prompt-json (prompt)
  (json-object "name" (mcp-prompt-name prompt)
               "description" (mcp-prompt-description prompt)
               "arguments" (or (mcp-prompt-arguments prompt) #())))

(defun %json-value (value)
  "VALUE, with JSON null (:NULL) as NIL. JSON false decodes to NIL already."
  (if (eq value :null) nil value))

(defun %parse-tool (obj)
  "An MCP-TOOL with every field of the tool object OBJ (0.4.0, #14)."
  (make-mcp-tool (param obj "name")
                 :title (%json-value (param obj "title"))
                 :description (%json-value (param obj "description"))
                 :input-schema (%json-value (param obj "inputSchema"))
                 :output-schema (%json-value (param obj "outputSchema"))
                 :annotations (%json-value (param obj "annotations"))
                 :icons (%json-value (param obj "icons"))
                 :meta (%json-value (param obj "_meta"))))

(defun %parse-resource (obj)
  (make-mcp-resource (param obj "uri")
                     :name (param obj "name")
                     :description (param obj "description")
                     :mime-type (param obj "mimeType")))

(defun %parse-prompt (obj)
  (make-mcp-prompt (param obj "name")
                   :description (param obj "description")
                   :arguments (param obj "arguments")))

(defun %server-info (server)
  (json-object "name" (mcp-peer-name server)
               "version" (mcp-peer-version server)
               "title" (or (mcp-peer-title server) :omit)))

(defun %server-capabilities (server)
  (declare (ignore server))
  (json-object "tools" (json-object "listChanged" t)
               "resources" (json-object "listChanged" t "subscribe" t)
               "prompts" (json-object "listChanged" t)
               "completions" (json-object)
               "logging" (json-object)))

(defun %unsupported-version (requested)
  (error 'mcp-error
         :message "Unsupported protocol version"
         :code +mcp-error-unsupported-protocol-version+
         :data (json-object "supported" (coerce *supported-protocol-versions* 'vector)
                            "requested" requested)))

(defun %request-version (params)
  (param (param params "_meta") "io.modelcontextprotocol/protocolVersion"))

(defun %check-version (params)
  (let ((ver (%request-version params)))
    (when (and ver (not (member ver *supported-protocol-versions* :test #'string=)))
      (%unsupported-version ver))))

(defun %check-modern-meta (method params)
  "Modern requests MUST carry protocolVersion + clientCapabilities."
  (when (%request-modern-p method params)
    (let ((meta (param params "_meta")))
      (unless (and meta (stringp (param meta "io.modelcontextprotocol/protocolVersion")))
        (error 'mcp-error
               :message "missing _meta.io.modelcontextprotocol/protocolVersion"
               :code rpc-protocol:+invalid-params+))
      (unless (param meta "io.modelcontextprotocol/clientCapabilities")
        (error 'mcp-error
               :message "missing _meta.io.modelcontextprotocol/clientCapabilities"
               :code rpc-protocol:+invalid-params+))
      (let ((lvl (param meta "io.modelcontextprotocol/logLevel")))
        (when (and lvl (not (member lvl *mcp-log-levels* :test #'string=)))
          (error 'mcp-error
                 :message (format nil "invalid log level ~s" lvl)
                 :code rpc-protocol:+invalid-params+))))))

(defun %request-modern-p (method params)
  (let ((ver (%request-version params)))
    (cond
      ((string= method "server/discover") t)
      ((or (string= method "initialize")
           (string= method "notifications/initialized"))
       nil)
      (ver (modern-protocol-version-p ver))
      (t nil))))

(defun %maybe-complete (obj modern-p &optional extra-meta)
  (when (and modern-p (hash-table-p obj))
    (unless (gethash "resultType" obj)
      (setf (gethash "resultType" obj) "complete"))
    (when extra-meta
      (setf (gethash "_meta" obj) (%merge-meta (gethash "_meta" obj) extra-meta))))
  obj)

(defun %merge-meta (own extra)
  "0.6.0 (#22): a fresh _meta with OWN's keys (hash table or alist), then
EXTRA's (server-owned keys win). OWN itself is not written to."
  (let ((h (make-hash-table :test 'equal)))
    (cond ((hash-table-p own)
           (maphash (lambda (k v) (setf (gethash k h) v)) own))
          ((consp own)
           (loop for (k . v) in own do (setf (gethash k h) v))))
    (maphash (lambda (k v) (setf (gethash k h) v)) extra)
    h))

(defun %server-result-meta (server)
  (json-object "io.modelcontextprotocol/serverInfo" (%server-info server)))

(defun %paginate (items cursor &key (limit *mcp-page-size*))
  (let* ((all (coerce items 'list))
         (start (if (and cursor (stringp cursor) (plusp (length cursor)))
                    (or (parse-integer cursor :junk-allowed t) 0)
                    0))
         (start (min (max 0 start) (length all)))
         (rest (nthcdr start all))
         (page (subseq rest 0 (min limit (length rest))))
         (next (when (> (length rest) limit)
                 (princ-to-string (+ start limit)))))
    (values page next)))

(defun %with-cache (obj &key (ttl-ms +mcp-default-ttl-ms+) (scope "public"))
  "SEP-2549 CacheableResult: ttlMs + cacheScope on list/read results."
  (when (hash-table-p obj)
    (unless (gethash "ttlMs" obj)
      (setf (gethash "ttlMs" obj) ttl-ms))
    (unless (gethash "cacheScope" obj)
      (setf (gethash "cacheScope" obj) scope)))
  obj)

;;; --- registry -------------------------------------------------------------

(defgeneric register-tool (server tool &key)
  (:method ((server mcp-server) (tool mcp-tool) &key)
    (%registry-put server #'mcp-server-tools (mcp-tool-name tool) tool)
    tool))

(defgeneric register-resource (server resource &key)
  (:method ((server mcp-server) (resource mcp-resource) &key)
    (%registry-put server #'mcp-server-resources (mcp-resource-uri resource) resource)
    resource))

(defgeneric register-prompt (server prompt &key)
  (:method ((server mcp-server) (prompt mcp-prompt) &key)
    (%registry-put server #'mcp-server-prompts (mcp-prompt-name prompt) prompt)
    prompt))

;;; --- discover / initialize / ping / cancel --------------------------------

(defun %call-with-era (client era thunk)
  "THUNK with CLIENT in ERA. A non-local exit puts era and version back: a server
that did not answer said nothing about its era (0.13.0, #49)."
  (let ((old-era (mcp-client-era client))
        (old-version (mcp-client-protocol-version client))
        (done nil))
    (setf (mcp-client-era client) era)
    (unwind-protect (multiple-value-prog1 (funcall thunk)
                      (setf done t))
      (unless done
        (setf (mcp-client-era client) old-era
              (mcp-client-protocol-version client) old-version)))))

(defgeneric mcp-discover (peer &key protocol-version capabilities client-info))

(defmethod mcp-discover ((server mcp-server) &key protocol-version capabilities client-info)
  (declare (ignore capabilities client-info))
  (let ((ver (or protocol-version +mcp-protocol-version+)))
    (unless (member ver *supported-protocol-versions* :test #'string=)
      (%unsupported-version ver))
    (%set-session-protocol-version server ver)
    (%maybe-complete
     (%with-cache
      (json-object "supportedVersions" (coerce *supported-protocol-versions* 'vector)
                   "capabilities" (%server-capabilities server)
                   "instructions" (or (mcp-server-instructions server) :omit)))
     t
     (%server-result-meta server))))

(defmethod mcp-discover ((client mcp-client) &key protocol-version capabilities client-info)
  (when client-info
    (setf (mcp-peer-name client) (or (param client-info "name") (mcp-peer-name client))
          (mcp-peer-version client) (or (param client-info "version")
                                        (mcp-peer-version client))))
  (when capabilities
    (setf (mcp-client-client-capabilities client) capabilities))
  (let ((result (%call-with-era
                 client :modern
                 (lambda ()
                   (when protocol-version
                     (setf (mcp-client-protocol-version client) protocol-version))
                   (%rpc-call client "server/discover" (json-object))))))
    (setf (mcp-client-server-info client)
          (or (param (param result "_meta") "io.modelcontextprotocol/serverInfo")
              (param result "serverInfo"))
          (mcp-client-server-capabilities client) (param result "capabilities")
          (mcp-client-instructions client) (param result "instructions"))
    result))

(defgeneric mcp-initialize (peer &key protocol-version capabilities client-info server-info))

(defmethod mcp-initialize ((server mcp-server) &key protocol-version capabilities
                                                 client-info server-info)
  (declare (ignore capabilities client-info))
  (let ((ver (if (and protocol-version
                      (member protocol-version *supported-protocol-versions* :test #'string=))
                 protocol-version
                 +mcp-legacy-protocol-version+)))
    (%set-session-protocol-version server ver)
    (json-object "protocolVersion" ver
                 "capabilities" (%server-capabilities server)
                 "serverInfo" (or server-info (%server-info server))
                 "instructions" (or (mcp-server-instructions server) :omit))))

(defun %legacy-initialize (client &key protocol-version capabilities client-info)
  (let* ((ver (or protocol-version +mcp-legacy-protocol-version+))
         (info (or client-info
                   (json-object "name" (mcp-peer-name client)
                                "version" (mcp-peer-version client))))
         (caps (or capabilities (%client-capabilities client)))
         (result (%rpc-call client "initialize"
                            (json-object "protocolVersion" ver
                                         "capabilities" caps
                                         "clientInfo" info))))
    (%rpc-notify client "notifications/initialized" (json-object))
    (setf (mcp-client-era client) :legacy
          (mcp-client-protocol-version client) (or (param result "protocolVersion") ver)
          (mcp-client-server-info client) (param result "serverInfo")
          (mcp-client-server-capabilities client) (param result "capabilities")
          (mcp-client-instructions client) (param result "instructions"))
    result))

(defun %supported-from-error (err)
  (let ((raw (param (mcp-error-data err) "supported")))
    (cond
      ((null raw) nil)
      ((vectorp raw) (coerce raw 'list))
      ((listp raw) raw)
      (t (list raw)))))

(defmethod mcp-initialize ((client mcp-client) &key protocol-version capabilities
                                                 client-info server-info)
  "Connect CLIENT. With era :UNKNOWN: server/discover, and initialize when the
server answers that with an error. A connection that fails is signalled and leaves
the era as it was, so a later call tries both again."
  (declare (ignore server-info))
  (flet ((discover (version)
           (mcp-discover client :protocol-version version
                                :capabilities capabilities :client-info client-info))
         (legacy (version)
           (%legacy-initialize client :protocol-version version
                                      :capabilities capabilities :client-info client-info)))
    (ecase (mcp-client-era client)
      (:legacy (legacy (or protocol-version +mcp-legacy-protocol-version+)))
      (:modern (discover (or protocol-version +mcp-protocol-version+)))
      (:unknown
       (let* ((version (or protocol-version +mcp-protocol-version+))
              (refusal (block answer
                         ;; HANDLER-BIND: a failed connection keeps its RETRY
                         (handler-bind
                             ((mcp-error
                                (lambda (c)
                                  (unless (typep (mcp-error-cause c)
                                                 'rpc-protocol:rpc-transport-error)
                                    (return-from answer c)))))
                           (return-from mcp-initialize (discover version))))))
         (log-protocol:info "server/discover refused" :code (mcp-error-code refusal))
         (if (and (eql (mcp-error-code refusal) +mcp-error-unsupported-protocol-version+)
                  (not (equal version +mcp-protocol-version+))
                  (member +mcp-protocol-version+ (%supported-from-error refusal)
                          :test #'string=))
             (discover +mcp-protocol-version+)
             ;; Any other refusal (FastMCP 3 uses -32602, not -32601) → initialize.
             (legacy +mcp-legacy-protocol-version+)))))))

(defgeneric mcp-ping (peer &key)
  (:method ((server mcp-server) &key)
    (json-object))
  (:method ((client mcp-client) &key)
    (%rpc-call client "ping" (json-object))))

(defgeneric mcp-cancel (peer &key request-id reason)
  (:documentation "On a client: send notifications/cancelled for REQUEST-ID. On a
server: what an arriving one does, cancelling the *MCP-CANCEL-TOKEN* of the
request that runs under REQUEST-ID in the current session (0.12.0); an id that is
not running is ignored.")
  (:method ((server mcp-server) &key request-id reason)
    (%cancel-running server request-id reason)
    t)
  (:method ((client mcp-client) &key request-id reason)
    (%rpc-notify client "notifications/cancelled"
                 (json-object "requestId" request-id "reason" reason))
    t))

;;; --- tools / resources / prompts ------------------------------------------

(defgeneric list-tools (peer &key cursor))
(defgeneric call-tool (peer name arguments &key))
(defgeneric list-resources (peer &key cursor))
(defgeneric read-resource (peer uri &key))
(defgeneric list-prompts (peer &key cursor))
(defgeneric get-prompt (peer name &key arguments))

(defmethod list-tools :around (peer &rest args)
  (declare (ignore peer args))
  (with-mcp-restarts (call-next-method)))

(defmethod call-tool :around (peer name arguments &rest args)
  (declare (ignore peer name arguments args))
  (with-mcp-restarts (call-next-method)))

(defmethod list-resources :around (peer &rest args)
  (declare (ignore peer args))
  (with-mcp-restarts (call-next-method)))

(defmethod read-resource :around (peer uri &rest args)
  (declare (ignore peer uri args))
  (with-mcp-restarts (call-next-method)))

(defmethod list-prompts :around (peer &rest args)
  (declare (ignore peer args))
  (with-mcp-restarts (call-next-method)))

(defmethod get-prompt :around (peer name &rest args)
  (declare (ignore peer name args))
  (with-mcp-restarts (call-next-method)))

(defmethod mcp-discover :around (peer &rest args)
  (declare (ignore peer args))
  (with-mcp-restarts (call-next-method)))

(defmethod mcp-initialize :around (peer &rest args)
  (declare (ignore peer args))
  (with-mcp-restarts (call-next-method)))

(defmethod list-tools ((server mcp-server) &key cursor)
  (declare (ignore cursor))
  (%registry-values server #'mcp-server-tools))

(defmethod call-tool ((server mcp-server) name arguments &key)
  "Run tool NAME. An error of its handler becomes an isError result; an MCP-ERROR
passes, with the restarts around it. So does MCP-INPUT-REQUIRED: PROVIDE-INPUT
and DECLINE-INPUT continue the handler. When nobody answers it, a direct call
signals MCP-ERROR; DISPATCH-MCP-METHOD answers input_required."
  (let ((tool (or (%registry-get server #'mcp-server-tools name)
                  (restart-case
                      (error 'mcp-unknown-tool :name name
                                               :message (format nil "unknown tool ~s" name)
                                               :code rpc-protocol:+invalid-params+)
                    (use-value (value)
                      :report "Use a supplied tool"
                      value)
                    (skip ()
                      :report "Skip the unknown tool"
                      (return-from call-tool
                        (tool-result
                         (list (make-text-content
                                (format nil "unknown tool ~s" name)))
                         :is-error t)))))))
    (setf arguments (repair-tool-arguments tool arguments))
    (validate-tool-arguments tool arguments)
    (let ((fn (mcp-tool-handler tool)))
      (unless fn
        (error 'mcp-error :message (format nil "tool ~s has no handler" name)
                          :code rpc-protocol:+invalid-params+))
      ;; HANDLER-BIND: an MCP-ERROR must keep its restarts, so the stack is
      ;; unwound only for an error that becomes the result
      (handler-bind ((error (lambda (e)
                              (unless (typep e 'mcp-error)
                                progn
                                  (log-protocol:warn "tool failed" :tool name :id *mcp-request-id*
                                                                   :condition (%condition-type e))
                                  (return-from call-tool
                                    (tool-result (list (make-text-content (format nil "~a" e)))
                                                 :is-error t))))))
        (%coerce-tool-result (funcall fn arguments))))))

(defmethod list-resources ((server mcp-server) &key cursor)
  (declare (ignore cursor))
  (%registry-values server #'mcp-server-resources))

(defun %resource-contents (uri text mime-type)
  (json-object "contents"
               (vector (json-object "uri" uri
                                    "mimeType" (or mime-type :omit)
                                    "text" (if (stringp text) text (princ-to-string text))))))

(defun %read-templated-resource (server uri)
  "Read URI through the first registered template that matches it and has a handler."
  (loop for tmpl in (%registry-values server #'mcp-server-resource-templates)
        for fn = (mcp-resource-template-handler tmpl)
        for vars = (and fn (match-uri-template (mcp-resource-template-uri tmpl) uri))
        when vars
          do (multiple-value-bind (text mime) (funcall fn uri (if (listp vars) vars '()))
               (return (%resource-contents uri text (or mime (mcp-resource-template-mime-type tmpl)))))))

(defmethod read-resource ((server mcp-server) uri &key)
  (let ((res (%registry-get server #'mcp-server-resources uri)))
    (cond (res
           (let ((fn (mcp-resource-handler res)))
             (%resource-contents uri (if fn (funcall fn res) "") (mcp-resource-mime-type res))))
          ((%read-templated-resource server uri))
          (t (error 'mcp-error :message (format nil "unknown resource ~s" uri)
                               :code rpc-protocol:+invalid-params+)))))

(defmethod list-prompts ((server mcp-server) &key cursor)
  (declare (ignore cursor))
  (%registry-values server #'mcp-server-prompts))

(defmethod get-prompt ((server mcp-server) name &key arguments)
  (let ((prompt (%registry-get server #'mcp-server-prompts name)))
    (unless prompt
      (error 'mcp-error :message (format nil "unknown prompt ~s" name)
                        :code rpc-protocol:+invalid-params+))
    (let ((fn (mcp-prompt-handler prompt)))
      (if fn
          (funcall fn arguments)
          (json-object "messages"
                       (vector (json-object
                                "role" "user"
                                "content" (make-text-content
                                           (or (mcp-prompt-description prompt)
                                               name)))))))))

(defmethod list-tools ((client mcp-client) &key cursor timeout)
  "→ (values TOOLS NEXT-CURSOR); NEXT-CURSOR is NIL on the last page (0.4.0)."
  (let* ((result (%rpc-call client "tools/list"
                            (json-object "cursor" (or cursor :omit))
                            :timeout timeout))
         (next (%next-cursor result)))
    (values (%vec-map (param result "tools") #'%parse-tool) next)))

(defmethod call-tool ((client mcp-client) name arguments &key timeout)
  "tools/call NAME, answering input_required rounds until the tool is done
(0.5.0, src/host.lisp rule 3, %CALL-TOOL-ROUNDS): every round carries the
answers given so far and the latest requestState, each with the full TIMEOUT,
up to the round limit; then MCP-ERROR."
  (%call-tool-rounds client name arguments timeout))

(defun %next-cursor (result)
  (let ((next (param result "nextCursor")))
    (and (stringp next) next)))

(defmethod list-resources ((client mcp-client) &key cursor)
  "→ (values RESOURCES NEXT-CURSOR); NEXT-CURSOR is NIL on the last page (0.6.0)."
  (let ((result (%rpc-call client "resources/list"
                           (json-object "cursor" (or cursor :omit)))))
    (values (%vec-map (param result "resources") #'%parse-resource)
            (%next-cursor result))))

(defmethod read-resource ((client mcp-client) uri &key)
  (%rpc-call client "resources/read" (json-object "uri" uri)))

(defmethod list-prompts ((client mcp-client) &key cursor)
  "→ (values PROMPTS NEXT-CURSOR); NEXT-CURSOR is NIL on the last page (0.6.0)."
  (let ((result (%rpc-call client "prompts/list"
                           (json-object "cursor" (or cursor :omit)))))
    (values (%vec-map (param result "prompts") #'%parse-prompt)
            (%next-cursor result))))

(defmethod get-prompt ((client mcp-client) name &key arguments)
  (%rpc-call client "prompts/get"
             (json-object "name" name "arguments" (or arguments :omit))))

(defmethod list-resource-templates ((client mcp-client) &key cursor)
  "→ (values TEMPLATES NEXT-CURSOR); NEXT-CURSOR is NIL on the last page (0.6.0)."
  (let ((result (%rpc-call client "resources/templates/list"
                           (json-object "cursor" (or cursor :omit)))))
    (values (%vec-map (param result "resourceTemplates")
                      (lambda (obj)
                        (make-mcp-resource-template
                         (param obj "uriTemplate")
                         :name (param obj "name")
                         :title (param obj "title")
                         :description (param obj "description")
                         :mime-type (param obj "mimeType"))))
            (%next-cursor result))))

(defmethod complete ((client mcp-client) ref argument &key context)
  (%rpc-call client "completion/complete"
             (json-object "ref" ref
                          "argument" argument
                          "context" (or context :omit))))

(defmethod listen-subscriptions ((client mcp-client) filters &key)
  (%rpc-call client "subscriptions/listen"
             (json-object "notifications" (or filters (json-object)))))

(defmethod set-log-level ((client mcp-client) level &key)
  "A 2026-07-28 client names LEVEL in every request from now on; before that,
logging/setLevel tells the server."
  (%check-log-level level)
  (setf (mcp-client-log-level client) level)
  (if (eq (mcp-client-era client) :modern)
      (json-object)
      (%rpc-call client "logging/setLevel" (json-object "level" level))))

(defmethod notify-tools-list-changed ((client mcp-client) &key)
  (%rpc-notify client "notifications/tools/list_changed" (json-object)))

(defmethod notify-resources-list-changed ((client mcp-client) &key)
  (%rpc-notify client "notifications/resources/list_changed" (json-object)))

(defmethod notify-resources-updated ((client mcp-client) uri &key)
  (%rpc-notify client "notifications/resources/updated" (json-object "uri" uri)))

(defmethod notify-prompts-list-changed ((client mcp-client) &key)
  (%rpc-notify client "notifications/prompts/list_changed" (json-object)))

;;; --- JSON-RPC dispatch / serve --------------------------------------------

(defun %resource-template-json (tmpl)
  (json-object "uriTemplate" (mcp-resource-template-uri tmpl)
               "name" (mcp-resource-template-name tmpl)
               "title" (or (mcp-resource-template-title tmpl) :omit)
               "description" (mcp-resource-template-description tmpl)
               "mimeType" (or (mcp-resource-template-mime-type tmpl) :omit)))

(defun %paged-catalog (items encoder cursor)
  (multiple-value-bind (page next)
      (%paginate items cursor)
    (values (map 'vector encoder page) next)))

(defun %dispatch-mcp-method (server method params)
  "DISPATCH-MCP-METHOD without the cancel token."
  (let ((params (%ensure-params params)))
    (%check-version params)
    (%check-modern-meta method params)
    (let* ((modern-p (%request-modern-p method params))
           (*request-log-level*
             (if modern-p
                 (param (param params "_meta") "io.modelcontextprotocol/logLevel")
                 :session))
           (meta (%server-result-meta server)))
      (flet ((fail (msg &optional (code rpc-protocol:+invalid-params+))
               (error 'rpc-protocol:rpc-error :message msg :code code))
             (done (obj)
               (%maybe-complete obj modern-p meta)))
        (handler-case
            (cond
              ((string= method "server/discover")
               (mcp-discover server :protocol-version (or (%request-version params)
                                                          +mcp-protocol-version+)))
              ((string= method "initialize")
               (mcp-initialize server
                               :protocol-version (param params "protocolVersion")
                               :capabilities (param params "capabilities")
                               :client-info (param params "clientInfo")))
              ((string= method "notifications/initialized")
               (json-object))
              ((string= method "ping")
               (done (mcp-ping server)))
              ((string= method "notifications/cancelled")
               (mcp-cancel server
                           :request-id (param params "requestId")
                           :reason (param params "reason"))
               (json-object))
              ;; client-to-server notifications: accepted, never echoed back
              ((string= method "notifications/progress")
               (json-object))
              ((string= method "notifications/message")
               (%check-log-level (param params "level"))
               (json-object))
              ((string= method "notifications/roots/list_changed")
               (json-object))
              ((string= method "tools/list")
               (multiple-value-bind (vec next)
                   (%paged-catalog (list-tools server :cursor (param params "cursor"))
                                   #'%tool-json (param params "cursor"))
                 (done (%with-cache
                        (json-object "tools" vec "nextCursor" (or next :omit))))))
              ((string= method "tools/call")
               (let ((*progress-token* (param (param params "_meta") "progressToken")))
                 (done (%call-with-input-responses   ; 0.5.0: MRTR answers (src/host.lisp rule 2)
                        params
                        (lambda ()
                          (call-tool server (or (param params "name") (fail "missing tool name"))
                                     (param params "arguments")))))))
              ((string= method "resources/subscribe")
               (done (subscribe-resource server (or (param params "uri") (fail "missing uri")))))
              ((string= method "resources/unsubscribe")
               (done (unsubscribe-resource server (or (param params "uri") (fail "missing uri")))))
              ((string= method "resources/list")
               (multiple-value-bind (vec next)
                   (%paged-catalog (list-resources server :cursor (param params "cursor"))
                                   #'%resource-json (param params "cursor"))
                 (done (%with-cache
                        (json-object "resources" vec "nextCursor" (or next :omit))))))
              ((string= method "resources/read")
               (done (%with-cache
                      (read-resource server (or (param params "uri") (fail "missing uri"))))))
              ((string= method "resources/templates/list")
               (multiple-value-bind (vec next)
                   (%paged-catalog (list-resource-templates server
                                                            :cursor (param params "cursor"))
                                   #'%resource-template-json (param params "cursor"))
                 (done (%with-cache
                        (json-object "resourceTemplates" vec
                                     "nextCursor" (or next :omit))))))
              ((string= method "prompts/list")
               (multiple-value-bind (vec next)
                   (%paged-catalog (list-prompts server :cursor (param params "cursor"))
                                   #'%prompt-json
                                   (param params "cursor"))
                 (done (%with-cache
                        (json-object "prompts" vec "nextCursor" (or next :omit))))))
              ((string= method "prompts/get")
               (done (get-prompt server (or (param params "name") (fail "missing prompt name"))
                                 :arguments (param params "arguments"))))
              ((string= method "completion/complete")
               (done (complete server
                               (or (param params "ref") (fail "missing ref"))
                               (or (param params "argument") (fail "missing argument"))
                               :context (param params "context"))))
              ((string= method "subscriptions/listen")
               (done (listen-subscriptions server (param params "notifications"))))
              ((string= method "logging/setLevel")
               (done (set-log-level server
                                    (or (param params "level") (fail "missing level")))))
              ((string= method "sampling/createMessage")
               (fail "sampling/createMessage is an MRTR input request, not a client RPC"
                     rpc-protocol:+method-not-found+))
              ((string= method "elicitation/create")
               (fail "elicitation/create is an MRTR input request, not a client RPC"
                     rpc-protocol:+method-not-found+))
              ((string= method "roots/list")
               (fail "roots/list is an MRTR input request, not a client RPC"
                     rpc-protocol:+method-not-found+))
              (t
               (error 'rpc-protocol:rpc-error
                      :code rpc-protocol:+method-not-found+
                      :message (format nil "unknown MCP method ~s" method))))
          (mcp-input-required (c)
            (%maybe-complete
             (input-required-result (mcp-input-required-requests c)
                                    (mcp-input-required-state c))
             t meta)))))))

(defun dispatch-mcp-method (server method params)
  "HANDLER for rpc-serve. METHOD is a string. Returns a JSON-able result. With
*MCP-REQUEST-ID* bound to the request's id, *MCP-CANCEL-TOKEN* is its cancel token
meanwhile (0.12.0). Runs in a :SERVER span, a child of the trace context in _meta
or else of the current span (0.13.0)."
  (%with-method-span (method params :server *mcp-request-id* :parent (%remote-parent params))
    (%mark-tool-error
     method
     (%call-cancelable server method
                       (lambda () (%dispatch-mcp-method server method params))))))

(defun serve-mcp (server &key (transport rpc-protocol:*rpc-transport*))
  (rpc-protocol:rpc-serve
   (lambda (method params)
     (with-mcp-errors-as-rpc-errors ()
       (handler-case (dispatch-mcp-method server method params)
         (mcp-input-required (c)
           (input-required-result (mcp-input-required-requests c)
                                  (mcp-input-required-state c))))))
   :transport transport))

(defgeneric backend-mcp-connect (backend &key)
  (:method ((backend mcp-backend) &key)
    (error 'mcp-error :message "backend-mcp-connect not implemented")))

(defgeneric backend-mcp-serve (backend server &key)
  (:method ((backend mcp-backend) server &key)
    (declare (ignore server))
    (error 'mcp-error :message "backend-mcp-serve not implemented")))

(defun mcp-connect (&rest args &key (backend *mcp-backend*) &allow-other-keys)
  (apply #'backend-mcp-connect (%ensure-backend backend)
         (loop for (k v) on args by #'cddr
               unless (eq k :backend)
                 collect k and collect v)))

(defun mcp-serve (server &rest args &key (backend *mcp-backend*) &allow-other-keys)
  (apply #'backend-mcp-serve (%ensure-backend backend) server
         (loop for (k v) on args by #'cddr
               unless (eq k :backend)
                 collect k and collect v)))

(defun use-mcp-backend (backend)
  (setf *mcp-backend* backend))
