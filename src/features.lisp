(in-package #:mcp-protocol)

;;; Spec GFs. Default methods are protocol-complete; backends specialize I/O.

(defun %not-implemented (what)
  (error 'mcp-error
         :message (format nil "~a is not implemented" what)
         :code rpc-protocol:+method-not-found+))

;;; The request in this thread (0.13.0). One of 2026-07-28 or later says everything
;;; about its client itself; an older one relies on its session.

(defvar *request-server* nil
  "The server that handles the request, or NIL.")

(defvar *request-meta* nil
  "_meta of the request when it is of 2026-07-28 or later, else NIL.")

(defvar *mcp-requester* nil
  "Function (METHOD PARAMS) that sends the client a request and returns its result,
or NIL. A backend binds it around the handler calls of a connection where a server
can do that while it answers. Used for sessions before 2026-07-28, which have no
input requests (0.13.0).")

(defun missing-client-capability (capabilities)
  (error 'mcp-error
         :message "Missing required client capability"
         :code +mcp-error-missing-client-capability+
         :data (json-object "requiredCapabilities" capabilities)))

(defun require-client-capability (params capability-key)
  (let ((caps (param (param params "_meta")
                     "io.modelcontextprotocol/clientCapabilities")))
    (unless (and caps (param caps capability-key))
      (missing-client-capability (json-object capability-key (json-object))))))

(defun input-required-result (input-requests &optional request-state)
  (unless (or input-requests request-state)
    (error 'mcp-error
           :message "InputRequiredResult needs inputRequests or requestState"
           :code rpc-protocol:+invalid-params+))
  (json-object "resultType" "input_required"
               "inputRequests" (or input-requests :omit)
               "requestState" (or request-state :omit)))

(defun %input-or-signal (id capability method params request-state)
  "0.5.0 (src/host.lisp rule 2): the client's answer to input request ID when
the tools/call being handled carries one (MCP-INPUT-RESPONSE), signalling
nothing. A client before 2026-07-28 that can be asked for CAPABILITY is sent METHOD
as a request, and its result returned (0.13.0, #39). Otherwise signal
MCP-INPUT-REQUIRED for METHOD with PARAMS as 0.4, with the PROVIDE-INPUT /
DECLINE-INPUT restarts."
  (multiple-value-bind (value present-p) (mcp-input-response id)
    (cond
      (present-p value)
      ((and (null *request-meta*) (mcp-client-can-p capability))
       (%with-method-span (method params :client nil)
         (handler-case (funcall *mcp-requester* method params)
           (rpc-protocol:rpc-error (c) (%signal-as-mcp-error c)))))
      (t
       (%signal-input-required
        :input-requests (json-object id (json-object "method" method "params" params))
        :request-state request-state)))))

(defun request-sampling (params &key (id "sample") request-state)
  "Ask the client for sampling/createMessage with PARAMS; as REQUEST-ELICITATION."
  (%input-or-signal id "sampling" "sampling/createMessage" (or params (json-object))
                    request-state))

(defun %elicit-params (params)
  "PARAMS (an MCP-ELICIT-REQUEST, or a JSON object taken as it is) as JSON."
  (if (typep params 'mcp-elicit-request)
      (json-object "mode" (mcp-elicit-request-mode params)
                   "message" (mcp-elicit-request-message params)
                   "requestedSchema" (or (mcp-elicit-request-schema params) :omit)
                   "url" (or (mcp-elicit-request-url params) :omit)
                   "elicitationId" (or (mcp-elicit-request-id params) :omit))
      (or params (json-object))))

(defun request-elicitation (params &key (id "elicit") request-state)
  "Ask the client for elicitation/create with PARAMS, a JSON object or an
MCP-ELICIT-REQUEST, as input request ID. → the client's result (its \"action\" is
accept, decline or cancel) when the tools/call being handled answers ID (0.5.0).
In a session before 2026-07-28 the client gets a request and this waits for the
result; an error it answers is an MCP-ERROR (0.13.0). Otherwise signals
MCP-INPUT-REQUIRED (restarts PROVIDE-INPUT, DECLINE-INPUT). MCP-CLIENT-CAN-P says
beforehand whether the client can be asked."
  (%input-or-signal id "elicitation" "elicitation/create" (%elicit-params params)
                    request-state))

(defun request-roots (&key (id "roots") request-state)
  "Ask the client for roots/list; as REQUEST-ELICITATION."
  (%input-or-signal id "roots" "roots/list" (json-object) request-state))

(defgeneric register-resource-template (server template &key)
  (:method ((server mcp-server) (template mcp-resource-template) &key)
    (%registry-put server #'mcp-server-resource-templates
                   (mcp-resource-template-uri template) template)
    template))

(defgeneric list-resource-templates (peer &key cursor)
  (:method ((server mcp-server) &key cursor)
    (declare (ignore cursor))
    (%registry-values server #'mcp-server-resource-templates)))

(defgeneric complete (peer ref argument &key context)
  (:method ((server mcp-server) ref argument &key context)
    (declare (ignore context))
    (let* ((type (param ref "type"))
           (name (or (param ref "name") (param ref "uri")))
           (arg-name (param argument "name"))
           (arg-value (or (param argument "value") ""))
           (fn (cond
                 ((equal type "ref/prompt")
                  (let ((p (%registry-get server #'mcp-server-prompts name)))
                    (and p (mcp-prompt-complete p))))
                 ((equal type "ref/resource")
                  (let ((tmpl (or (%registry-get server #'mcp-server-resource-templates name)
                                  (%registry-get server #'mcp-server-resource-templates (param ref "uri")))))
                    (and tmpl (mcp-resource-template-complete tmpl)))))))
      (json-object
       "completion"
       (json-object
        "values" (coerce (if fn
                             (funcall fn arg-name arg-value)
                             #())
                         'vector)
        "hasMore" :false)))))

;;; Sessions (0.8.0, #31). Subscriptions, log level and protocol version belong to
;;; the client session a request came in on. The transport names it by binding
;;; *MCP-SESSION* and drops it with END-MCP-SESSION when the connection ends.

(defvar *mcp-session* nil
  "Key (compared with EQUAL) of the client session the current request belongs to.
A transport binds it per connection (stdio) or per Mcp-Session-Id (HTTP) and calls
END-MCP-SESSION when that ends. NIL is the default session.")

(defun %session-limit-error (reason what limit)
  (error 'mcp-error :message (format nil "~a limit (~d) reached" what limit)
                    :code rpc-protocol:+invalid-params+
                    :data (json-object "reason" reason)))

(defun %session-state (server session &key create)
  "SESSION's state on SERVER; with CREATE, made when missing. Call with the lock held."
  (let ((table (%mcp-server-sessions server)))
    (or (gethash session table)
        (when create
          (let ((max (mcp-server-max-sessions server)))
            (when (and max (>= (hash-table-count table) max))
              (%session-limit-error "sessionLimit" "session" max)))
          (setf (gethash session table) (make-%mcp-session-state))))))

(defun mcp-session-live-p (server &optional (session *mcp-session*))
  "True while SERVER keeps state for SESSION: from its initialize (or first
subscription or log level) until END-MCP-SESSION. 0.10.0 (#36)."
  (%with-server-lock (server)
    (and (%session-state server session) t)))

(defgeneric mcp-session-ended (server session)
  (:documentation "Called by END-MCP-SESSION once SESSION's state is gone, once per live
session, outside the server's lock. Specialize it on your server class to drop
what you keep per session; the default does nothing. 0.10.0 (#36).")
  (:method (server session)
    (declare (ignore server session))
    nil))

(defun end-mcp-session (server &optional (session *mcp-session*))
  "Drop everything SERVER keeps for SESSION: subscriptions, log level, protocol
version; then MCP-SESSION-ENDED when it was live. Transports call it when the
connection or session ends."
  (when (%with-server-lock (server)
          (progn
            (setf (%mcp-server-early-cancels server)
                  (remove session (%mcp-server-early-cancels server) :key #'caar :test #'equal))
            (remhash session (%mcp-server-sessions server))))
    (mcp-session-ended server session))
  t)

(defmacro with-mcp-session ((server session) &body body)
  "Run BODY with *MCP-SESSION* bound to SESSION, then END-MCP-SESSION on SERVER."
  (let ((s (gensym "SERVER")) (k (gensym "SESSION")))
    `(let* ((,s ,server) (,k ,session) (*mcp-session* ,k))
       (unwind-protect (progn ,@body)
         (end-mcp-session ,s ,k)))))

;;; Cancelled requests (0.12.0, #25). A request that came with an id runs with an
;;; event-protocol cancel token; notifications/cancelled of the same session
;;; cancels it. Cooperative: the tool looks at the token, or hands it on.

(defvar *mcp-request-id* nil
  "Id of the JSON-RPC request being answered. A transport binds it around its
handler; NIL (a notification, or a transport that does not say): not cancelable.")

(defvar *mcp-cancel-token* nil
  "The event-protocol CANCEL-TOKEN of the request this thread answers, or NIL.
Pass it to what waits for you: ON-CANCEL, :TOKEN arguments, io-socket's
WITH-IO-CANCEL. A thread the tool starts does not see the binding: give it the token.")

(defun mcp-request-cancelled-p ()
  "True once the client cancelled the request this thread answers."
  (and *mcp-cancel-token*
       (event-protocol:cancel-token-canceled-p *mcp-cancel-token*)))

(defun check-mcp-cancelled ()
  "Signal MCP-REQUEST-CANCELLED once the client cancelled the request this thread
answers, else → NIL."
  (event-protocol:check-cancel *mcp-cancel-token*)
  nil)

(defconstant +max-early-cancels+ 32)

(defun %call-cancelable (server method thunk)
  "THUNK with a cancel token under *MCP-REQUEST-ID*. The specification lets no
one cancel initialize."
  (if (or (null *mcp-request-id*) (string= method "initialize"))
      (let ((*mcp-cancel-token* nil)) (funcall thunk))
      (let* ((key (cons *mcp-session* *mcp-request-id*))
             (table (%mcp-server-running server))
             (token (event-protocol:make-cancel-token))
             (*mcp-cancel-token* token)
             (early (%with-server-lock (server)
                      (push token (gethash key table))
                      (let ((early (assoc key (%mcp-server-early-cancels server) :test #'equal)))
                        (when early
                          (setf (%mcp-server-early-cancels server)
                                (remove early (%mcp-server-early-cancels server))))
                        early))))
        (when early (event-protocol:request-cancel token (cdr early)))
        (unwind-protect (funcall thunk)
          (%with-server-lock (server)
            (let ((others (remove token (gethash key table))))
              (if others
                  (setf (gethash key table) others)
                  (remhash key table))))))))

(defun %cancel-running (server request-id reason)
  "Cancel what the current session has running under REQUEST-ID; nothing: keep it
for a request that is about to start."
  (let* ((key (cons *mcp-session* request-id))
         (condition (make-condition 'mcp-request-cancelled
                                    :id request-id :reason (and (stringp reason) reason)))
         (tokens (%with-server-lock (server)
                   (or (copy-list (gethash key (%mcp-server-running server)))
                       (let ((early (acons key condition (%mcp-server-early-cancels server))))
                         (setf (%mcp-server-early-cancels server)
                               (subseq early 0 (min (length early) +max-early-cancels+)))
                         nil)))))
    ;; outside the lock: ON-CANCEL functions run here
    (dolist (token tokens)
      (event-protocol:request-cancel token condition))))

(defun mcp-server-subscriptions (server &optional (session *mcp-session*))
  "SESSION's subscriptions/listen entries (MCP-SUBSCRIPTION), newest first."
  (%with-server-lock (server)
    (let ((state (%session-state server session)))
      (and state (copy-list (%session-subscriptions state))))))

(defun mcp-server-resource-subscriptions (server &optional (session *mcp-session*))
  "URIs SESSION subscribed with resources/subscribe."
  (%with-server-lock (server)
    (let ((state (%session-state server session)))
      (and state (loop for uri being the hash-keys of (%session-resource-uris state)
                       collect uri)))))

(defun mcp-session-protocol-version (server &optional (session *mcp-session*))
  "Protocol version SESSION negotiated, else SERVER's default."
  (or (%with-server-lock (server)
        (let ((state (%session-state server session)))
          (and state (%session-protocol-version state))))
      (mcp-server-protocol-version server)))

(defun %start-session (server version &key client-info client-capabilities)
  "Keep what the client of the current session negotiated and said of itself."
  (%with-server-lock (server)
    (let ((state (%session-state server *mcp-session* :create t)))
      (setf (%session-client-info state) client-info
            (%session-client-capabilities state) client-capabilities
            (%session-protocol-version state) version))))

(defun %client-said (server session key reader)
  "KEY of the request's _meta when SERVER handles one of SESSION that has it, else
READER of SESSION's state."
  (if (and *request-meta* (eq server *request-server*) (equal session *mcp-session*))
      (%json-value (param *request-meta* key))
      (%with-server-lock (server)
        (let ((state (%session-state server session)))
          (and state (%json-value (funcall reader state)))))))

(defun mcp-session-client-info (server &optional (session *mcp-session*))
  "What the client of SESSION says it is: the clientInfo object (name, version, …),
or NIL. From the request being handled in this thread when it is of 2026-07-28 or
later, else from initialize (0.13.0). Nobody checked it: for display and logs."
  (%client-said server session "io.modelcontextprotocol/clientInfo" #'%session-client-info))

(defun mcp-session-client-capabilities (server &optional (session *mcp-session*))
  "The capabilities object of SESSION's client, or NIL; from where
MCP-SESSION-CLIENT-INFO has its answer (0.13.0)."
  (%client-said server session "io.modelcontextprotocol/clientCapabilities"
                #'%session-client-capabilities))

(defun mcp-client-can-p (capability)
  "In a handler: true when the client can be asked for CAPABILITY (\"elicitation\",
\"sampling\", \"roots\") now, so REQUEST-ELICITATION and the others will reach it. It
declared the capability, and before 2026-07-28 the transport can also send it a
request (*MCP-REQUESTER*). NIL outside a request (0.13.0)."
  (and *request-server*
       (or *request-meta* *mcp-requester*)
       (%json-value (param (mcp-session-client-capabilities *request-server*) capability))
       t))

(defun %known-resource-uri-p (server uri)
  "True when URI names a registered resource or matches a registered template."
  (and (stringp uri)
       (or (%registry-get server #'mcp-server-resources uri)
           (some (lambda (tmpl) (match-uri-template (mcp-resource-template-uri tmpl) uri))
                 (%registry-values server #'mcp-server-resource-templates)))
       t))

(defgeneric listen-subscriptions (peer filters &key)
  (:method ((server mcp-server) filters &key)
    (let* ((max (mcp-server-max-subscriptions server))
           (uris (remove-if-not (lambda (uri) (%known-resource-uri-p server uri))
                                (%as-list (param filters "resourceSubscriptions"))))
           (uris (if (and max (> (length uris) max)) (subseq uris 0 max) uris))
           (sub (make-mcp-subscription
                 (format nil "listen-~d" (stack-atomic:atomic-integer-incf
                                          (%mcp-server-subscription-counter server)))
                 :tools-list-changed (and (param filters "toolsListChanged") t)
                 :resources-list-changed (and (param filters "resourcesListChanged") t)
                 :prompts-list-changed (and (param filters "promptsListChanged") t)
                 :resource-uris uris)))
      (%with-server-lock (server)
        (let* ((state (%session-state server *mcp-session* :create t))
               (subs (cons sub (%session-subscriptions state))))
          ;; past the cap the oldest entry goes: a client that listens again
          ;; after its stream dropped keeps working
          (setf (%session-subscriptions state)
                (if (and max (> (length subs) max)) (subseq subs 0 max) subs))))
      (json-object
       "notifications"
       (json-object
        "toolsListChanged" (mcp-subscription-tools-list-changed sub)
        "resourcesListChanged" (mcp-subscription-resources-list-changed sub)
        "promptsListChanged" (mcp-subscription-prompts-list-changed sub)
        "resourceSubscriptions"
        (coerce (or (mcp-subscription-resource-uris sub) #()) 'vector))))))

(defgeneric create-message (peer params &key)
  (:documentation "sampling/createMessage — client GF. Backend/host supplies the LLM.")
  (:method ((client mcp-client) params &key)
    (let ((fn (mcp-client-sampling-handler client)))
      (if fn
          (funcall fn params)
          (%not-implemented "sampling/createMessage"))))
  (:method ((server mcp-server) params &key)
    (declare (ignore params))
    (%not-implemented "sampling/createMessage on server")))

(defgeneric elicit (peer params &key)
  (:documentation "elicitation/create — client GF. Host collects user input.")
  (:method ((client mcp-client) params &key)
    (let ((fn (mcp-client-elicitation-handler client)))
      (if fn
          (funcall fn params)
          (%not-implemented "elicitation/create"))))
  (:method ((server mcp-server) params &key)
    (declare (ignore params))
    (%not-implemented "elicitation/create on server")))

(defgeneric list-roots (peer &key)
  (:documentation "roots/list — client GF.")
  (:method ((client mcp-client) &key)
    (json-object
     "roots"
     (map 'vector
          (lambda (root)
            (json-object "uri" (mcp-root-uri root)
                         "name" (or (mcp-root-name root) :omit)))
          (or (mcp-client-roots client) #()))))
  (:method ((server mcp-server) &key)
    (%not-implemented "roots/list on server")))

(defvar *mcp-notifier* nil
  "Function (METHOD PARAMS) a backend binds for one request, so notifications sent
while handling it travel with the response (an HTTP SSE stream). Takes precedence
over MCP-SERVER-NOTIFIER.")

(defvar *progress-token* nil
  "progressToken from _meta of the request being handled, or NIL.")

(defun mcp-notify (server method params)
  "Send notification METHOD with PARAMS to the client of SERVER.
T when sent; NIL when the current transport has no path for it."
  (let ((fn (or *mcp-notifier* (mcp-server-notifier server))))
    (when fn
      (funcall fn method params)
      t)))

(defun %check-log-level (level)
  (unless (member level *mcp-log-levels* :test #'string=)
    (error 'mcp-error :message (format nil "invalid log level ~s" level)
                      :code rpc-protocol:+invalid-params+)))

(defun %session-minimum-log-level (server)
  "→ the lowest level the current session gets, NIL for all, or :NONE."
  (multiple-value-bind (level version)
      (%with-server-lock (server)
        (let ((state (%session-state server *mcp-session*)))
          (and state (values (%session-log-level state) (%session-protocol-version state)))))
    (cond (level)
          ;; negotiated 2026-07-28: only a request can ask for messages
          ((modern-protocol-version-p version) :none)
          (t (mcp-server-log-level server)))))

(defun log-level-enabled-p (server level)
  "True when the client wants log messages at LEVEL. In a 2026-07-28 request: LEVEL
is at or above the _meta logLevel, never without one. Else: at or above the level
of the current session, or SERVER's default (all levels when neither is set); a
session of 2026-07-28 gets nothing outside a request."
  (flet ((rank (level) (position level *mcp-log-levels* :test #'string=)))
    (let ((min (if *request-meta*
                   (or (param *request-meta* "io.modelcontextprotocol/logLevel") :none)
                   (%session-minimum-log-level server))))
      (cond ((null min) t)
            ((eq min :none) nil)
            (t (>= (rank level) (rank min)))))))

(defgeneric mcp-log (peer level data &key logger)
  (:documentation "Emit notifications/message. Deprecated (SEP-2577); kept for the lifecycle window.")
  (:method ((server mcp-server) level data &key logger)
    (%check-log-level level)
    (when (log-level-enabled-p server level)
      (mcp-notify server "notifications/message"
                  (json-object "level" level "logger" (or logger :omit) "data" data)))
    (make-mcp-log-message level data :logger logger))
  (:method ((client mcp-client) level data &key logger)
    (let ((fn (mcp-client-log-handler client)))
      (when fn
        (funcall fn (make-mcp-log-message level data :logger logger)))
      t)))

(defgeneric set-log-level (peer level &key)
  (:documentation "Legacy logging/setLevel (pre-2026 per-request logLevel). Sets the
level of the current session (*MCP-SESSION*).")
  (:method ((server mcp-server) level &key)
    (%check-log-level level)
    (%with-server-lock (server)
      (setf (%session-log-level (%session-state server *mcp-session* :create t)) level))
    (json-object)))

(defgeneric send-progress (peer progress &key progress-token total message)
  (:documentation "notifications/progress for PROGRESS-TOKEN (default: the token of the
request being handled). Without a token nothing is sent.")
  (:method ((server mcp-server) progress &key progress-token total message)
    (let ((token (or progress-token *progress-token*)))
      (when token
        (mcp-notify server "notifications/progress"
                    (json-object "progressToken" token "progress" progress
                                 "total" (or total :omit) "message" (or message :omit))))
      (make-mcp-progress (or token "progress") progress :total total :message message)))
  (:method ((client mcp-client) progress &key progress-token total message)
    (let ((fn (mcp-client-progress-handler client)))
      (when fn
        (funcall fn (make-mcp-progress (or progress-token "progress") progress
                                       :total total :message message)))
      t)))

(defgeneric notify-tools-list-changed (peer &key)
  (:method ((server mcp-server) &key)
    (mcp-notify server "notifications/tools/list_changed" (json-object))))

(defgeneric notify-resources-list-changed (peer &key)
  (:method ((server mcp-server) &key)
    (mcp-notify server "notifications/resources/list_changed" (json-object))))

(defun resource-subscribed-p (server uri &optional (session nil session-p))
  "True when URI was subscribed with resources/subscribe or subscriptions/listen,
in SESSION when given, else in any session."
  (flet ((in-state-p (state)
           (or (gethash uri (%session-resource-uris state))
               (some (lambda (sub)
                       (member uri (mcp-subscription-resource-uris sub) :test #'equal))
                     (%session-subscriptions state)))))
    (%with-server-lock (server)
      (and (if session-p
               (let ((state (%session-state server session)))
                 (and state (in-state-p state)))
               (loop for state being the hash-values of (%mcp-server-sessions server)
                       thereis (in-state-p state)))
           t))))

(defgeneric notify-resources-updated (peer uri &key)
  (:documentation "notifications/resources/updated, sent only when URI is subscribed.")
  (:method ((server mcp-server) uri &key)
    (and (resource-subscribed-p server uri)
         (mcp-notify server "notifications/resources/updated" (json-object "uri" uri)))))

(defgeneric notify-prompts-list-changed (peer &key)
  (:method ((server mcp-server) &key)
    (mcp-notify server "notifications/prompts/list_changed" (json-object))))

(defgeneric subscribe-resource (peer uri &key)
  (:documentation "resources/subscribe (2025-11-25 era), for the current session.
A URI that names no resource and matches no template is refused, and so is one past
MCP-SERVER-MAX-SUBSCRIPTIONS.")
  (:method ((server mcp-server) uri &key)
    (unless (%known-resource-uri-p server uri)
      (error 'mcp-error :message (format nil "unknown resource ~s" uri)
                        :code rpc-protocol:+invalid-params+))
    (%with-server-lock (server)
      (let ((uris (%session-resource-uris (%session-state server *mcp-session* :create t)))
            (max (mcp-server-max-subscriptions server)))
        (unless (gethash uri uris)
          (when (and max (>= (hash-table-count uris) max))
            (%session-limit-error "subscriptionLimit" "resource subscription" max))
          (setf (gethash uri uris) t))))
    (json-object)))

(defgeneric unsubscribe-resource (peer uri &key)
  (:documentation "resources/unsubscribe (2025-11-25 era), for the current session.")
  (:method ((server mcp-server) uri &key)
    (%with-server-lock (server)
      (let ((state (%session-state server *mcp-session*)))
        (when state
          (remhash uri (%session-resource-uris state)))))
    (json-object)))

;;; URI templates (RFC 6570 level 1 and 2 shapes: {var} and {+var})

(defun %parse-uri-template (template)
  "List of literal strings and (:var name reserved-p) parts."
  (let ((parts '()) (start 0))
    (loop for open = (position #\{ template :start start)
          while open
          do (let ((close (or (position #\} template :start open)
                              (error 'mcp-error :message (format nil "bad URI template ~s" template)
                                                :code rpc-protocol:+invalid-params+))))
               (when (> open start) (push (subseq template start open) parts))
               (let* ((name (subseq template (1+ open) close))
                      (reserved (and (plusp (length name)) (char= (char name 0) #\+))))
                 (push (list :var (if reserved (subseq name 1) name) reserved) parts))
               (setf start (1+ close))))
    (when (< start (length template)) (push (subseq template start) parts))
    (nreverse parts)))

(defparameter +ascii-characters+
  (let ((s (make-string 128)))
    (dotimes (i 128 s) (setf (char s i) (code-char i))))
  "Every ASCII character: the :SAFE set that percent-escapes only non-ASCII.")

(defun %percent-decode (string)
  "Percent-decode a URI template value through encoding-protocol: raw non-ASCII
   characters are taken as their UTF-8 octets (IRI form), then the octets are
   decoded as strict UTF-8. Malformed escapes and invalid UTF-8 (overlong forms
   such as %C0%AF, surrogates, truncated sequences) signal MCP-ERROR
   (invalid params) with the ENCODING-DECODE-ERROR as its cause."
  (if (not (find #\% string))
      string
      (handler-case
          (encoding-protocol:percent-decode
           (encoding-protocol:percent-encode string :safe +ascii-characters+))
        (encoding-protocol:encoding-error (e)
          (error 'mcp-error
                 :message (format nil "invalid percent-encoding in URI ~S: ~A" string e)
                 :code rpc-protocol:+invalid-params+
                 :cause e)))))

(defvar *mcp-max-uri-length* 4096
  "URIs longer than this match no template (NIL: no limit). 0.8.0 (#30).")

(defun %previous-occurrences (literal uri)
  "Vector V of length (1+ (length URI)): (aref V p) is the greatest q <= p where
LITERAL occurs in URI, or -1."
  (let* ((n (length uri)) (m (length literal))
         (v (make-array (1+ n) :element-type 'fixnum :initial-element -1))
         (last -1))
    (dotimes (p (1+ n) v)
      (when (and (<= (+ p m) n) (string= literal uri :start2 p :end2 (+ p m)))
        (setf last p))
      (setf (aref v p) last))))

(defun match-uri-template (template uri)
  "Alist of (name . value) when URI matches TEMPLATE, else NIL (a match with no
variables returns T). {var} matches no literal /, {+var} matches anything; each
variable takes the longest value that lets the rest match. URIs longer than
*MCP-MAX-URI-LENGTH* match nothing.
Values are percent-decoded strictly (see %PERCENT-DECODE): a {var} value may
contain / or .. after decoding %2F, so handlers must validate it before use as a
path. Malformed or overlong escapes signal MCP-ERROR."
  (when (and *mcp-max-uri-length* (> (length uri) *mcp-max-uri-length*))
    (return-from match-uri-template nil))
  ;; 0.8.0 (#30): indices only (no subseq per candidate), candidate ends taken from
  ;; precomputed literal occurrences, and failed (part, position) states memoised,
  ;; so a long URI costs about (parts x length) steps.
  (let* ((parts (coerce (%parse-uri-template template) 'vector))
         (k (length parts))
         (n (length uri))
         (occurrences (map 'vector (lambda (part)
                                     (and (stringp part) (%previous-occurrences part uri)))
                           parts))
         (next-slash (let ((v (make-array (1+ n) :element-type 'fixnum)))
                       (loop with next = n
                             for p from n downto 0
                             do (when (and (< p n) (char= (char uri p) #\/))
                                  (setf next p))
                                (setf (aref v p) next))
                       v))
         (failed (make-array (* (1+ k) (1+ n)) :element-type 'bit :initial-element 0)))
    (labels (;; One function that calls itself, not two that call each other: on CCL up to
             ;; 1.14 a closure that refers to one made after it can go wrong when other
             ;; threads allocate (egao1980/cl-stack#1359).
             (walk (i pos acc)
               (let ((key (+ (* i (1+ n)) pos)))
                 (cond
                   ((= 1 (sbit failed key)) nil)
                   ((if (= i k)
                        (and (= pos n) (or (reverse acc) t))
                        (let ((part (aref parts i)))
                          (if (stringp part)
                              (let ((end (+ pos (length part))))
                                (and (<= end n) (string= part uri :start2 pos :end2 end)
                                     (walk (1+ i) end acc)))
                              (destructuring-bind (name reserved) (rest part)
                                (let ((limit (if reserved n (aref next-slash pos)))
                                      (next (and (< (1+ i) k) (aref parts (1+ i)))))
                                  (flet ((try (end)
                                           (walk (1+ i) end (acons name (cons pos end) acc))))
                                    (cond
                                      ((null next)
                                       (and (= limit n) (> n pos) (try n)))
                                      ((stringp next)
                                       (let ((occ (aref occurrences (1+ i))))
                                         (loop for end = (aref occ limit) then (aref occ (1- end))
                                               while (> end pos)
                                               do (let ((m (try end))) (when m (return m))))))
                                      (t
                                       (loop for end from limit downto (1+ pos)
                                             do (let ((m (try end))) (when m (return m)))))))))))))
                   (t (setf (sbit failed key) 1) nil)))))
      (let ((m (and
                ;; quick refusals: a literal that never occurs, or a last literal
                ;; that is not the URI's tail
                (every (lambda (occ) (or (null occ) (>= (aref occ n) 0))) occurrences)
                (let ((last (and (plusp k) (aref parts (1- k)))))
                  (or (not (stringp last))
                      (and (>= n (length last))
                           (string= last uri :start2 (- n (length last))))))
                (walk 0 0 '()))))
        (if (listp m)
            (loop for (name start . end) in m
                  collect (cons name (%percent-decode (subseq uri start end))))
            m)))))

(defgeneric fulfill-input-requests (peer input-requests &key)
  (:method ((client mcp-client) input-requests &key)
    (let ((out (json-object)))
      (when (hash-table-p input-requests)
        (maphash
         (lambda (id req)
           (let* ((method (param req "method"))
                  (params (param req "params"))
                  (value (cond
                           ((string= method "sampling/createMessage")
                            (create-message client params))
                           ((string= method "elicitation/create")
                            (elicit client params))
                           ((string= method "roots/list")
                            (list-roots client))
                           (t
                            (error 'mcp-error
                                   :message (format nil "unknown input request ~s" method)
                                   :code rpc-protocol:+invalid-params+)))))
             (setf (gethash id out) value)))
         input-requests))
      out)))

(defun %trivial-object-schema-p (schema)
  "{type: object} with no keyword that constrains it (annotations only): no compile
needed, any JSON object is valid. 0.8.0 (#32): keys are tested by presence, so
additionalProperties: false (decoded as NIL) is a constraint."
  (and (hash-table-p schema)
       (equal (gethash "type" schema) "object")
       (loop for key being the hash-keys of schema
             always (member key '("type" "$schema" "$id" "$comment" "title" "description")
                            :test #'equal))))

(defun %require-json-object (value)
  "VALUE when it is a JSON object or absent (NIL); else MCP-ERROR (inputSchema)."
  (if (or (null value) (hash-table-p value))
      value
      (%input-schema-error (format nil "arguments must be a JSON object, not ~a"
                                   (type-of value)))))

(defun %input-schema-error (message)
  (error 'mcp-error :message message
                    :code rpc-protocol:+invalid-params+
                    :data (json-object "reason" "inputSchema")))

(defun validate-json-schema (schema value &optional compiled)
  "Validate VALUE against a JSON Schema via schema-protocol-json:compile-validator."
  (unless (and schema (hash-table-p schema))
    (return-from validate-json-schema value))
  (when (%trivial-object-schema-p schema)
    (return-from validate-json-schema (%require-json-object value)))
  (handler-case
      (let ((validator (or compiled
                           (schema-protocol-json:compile-validator schema))))
        (schema-protocol-json:validate-instance validator (or value (json-object)))
        value)
    (schema-protocol-json:json-schema-validation-error (e)
      (error 'mcp-error
             :message (princ-to-string e)
             :code rpc-protocol:+invalid-params+
             :data (json-object "reason" "inputSchema")))
    (schema-protocol:schema-validation-error (e)
      (error 'mcp-error
             :message (princ-to-string e)
             :code rpc-protocol:+invalid-params+
             :data (json-object "reason" "inputSchema")))))

;;; Argument repair (before validation). Models carry habits over from other
;;; tools: "false" for false, "20" for 20, expectedHash for expected_hash.
;;; Where the input schema allows only one reading, fix it instead of failing
;;; the call and spending a turn.

(defun %name-variants (name)
  "NAME's other spellings: snake_case, camelCase and kebab-case."
  (let* ((words (let ((out '()) (word (make-string-output-stream)))
                  (flet ((flush () (let ((w (get-output-stream-string word)))
                                     (when (plusp (length w)) (push w out)))))
                    (loop for c across name
                          do (cond ((member c '(#\_ #\-)) (flush))
                                   ((upper-case-p c) (flush) (write-char (char-downcase c) word))
                                   (t (write-char c word))))
                    (flush))
                  (nreverse out))))
    (remove name
            (remove-duplicates
             (list (format nil "~{~A~^_~}" words)
                   (format nil "~A~{~:(~A~)~}" (first words) (rest words))
                   (format nil "~{~A~^-~}" words))
             :test #'string=)
            :test #'string=)))

(defun %repair-scalar (type value)
  "VALUE coerced to JSON Schema TYPE when it has one unambiguous reading, else VALUE."
  (flet ((numeric (v)
           ;; "12", "-3", "1.5": an integer or a decimal, nothing else
           (let* ((s (string-trim " " v))
                  (dot (position #\. s)))
             (multiple-value-bind (whole end) (parse-integer s :end dot :junk-allowed t)
               (cond ((null whole) nil)
                     ((and (null dot) (= end (length s))) whole)
                     ((and dot (= end dot) (< (1+ dot) (length s))
                           (every #'digit-char-p (subseq s (1+ dot))))
                      (let ((fraction (/ (parse-integer s :start (1+ dot)) (expt 10 (- (length s) dot 1)))))
                        (float (if (char= (char s 0) #\-) (- whole fraction) (+ whole fraction)) 1d0)))
                     (t nil))))))
    (cond ((and (equal type "boolean") (stringp value))
           (let ((s (string-downcase (string-trim " " value))))
             (cond ((member s '("true" "1" "yes") :test #'string=) t)
                   ((member s '("false" "0" "no") :test #'string=) nil)
                   (t value))))
          ((and (equal type "integer") (stringp value))
           (let ((n (numeric value))) (if (and n (= n (round n))) (round n) value)))
          ((and (equal type "number") (stringp value))
           (or (numeric value) value))
          ((and (equal type "string") (realp value))
           (princ-to-string value))
          (t value))))

(defgeneric repair-tool-arguments (tool arguments)
  (:documentation "ARGUMENTS (a JSON object) with common model mistakes fixed
where TOOL's input schema allows one reading: a property given under another
spelling of its name (camelCase, snake_case, kebab-case) is renamed, and a
string for a boolean / integer / number property (or a number for a string
one) is coerced. Runs before validation; returns the (possibly new) object.")
  (:method (tool arguments)
    (let* ((schema (mcp-tool-input-schema tool))
           (props (and (hash-table-p schema) (gethash "properties" schema))))
      (if (not (and (hash-table-p props) (hash-table-p arguments)))
          arguments
          (let ((fixed (make-hash-table :test (hash-table-test arguments))))
            (maphash (lambda (k v) (setf (gethash k fixed) v)) arguments)
            (maphash (lambda (name spec)
                       (unless (nth-value 1 (gethash name fixed))
                         (let ((alias (find-if (lambda (v) (and (nth-value 1 (gethash v fixed))
                                                                (not (nth-value 1 (gethash v props)))))
                                               (%name-variants name))))
                           (when alias
                             (setf (gethash name fixed) (gethash alias fixed))
                             (remhash alias fixed))))
                       (multiple-value-bind (value present) (gethash name fixed)
                         (when (and present (hash-table-p spec))
                           (setf (gethash name fixed) (%repair-scalar (gethash "type" spec) value)))))
                     props)
            fixed)))))

(defun validate-tool-arguments (tool arguments)
  "ARGUMENTS when they are a JSON object (or absent) valid against TOOL's input
schema; else MCP-ERROR (invalid params, reason inputSchema)."
  (%require-json-object arguments)
  (let ((schema (mcp-tool-input-schema tool)))
    (unless (or (mcp-tool-compiled-input-schema tool)
                (%trivial-object-schema-p schema)
                (not (hash-table-p schema)))
      (setf (mcp-tool-compiled-input-schema tool)
            (schema-protocol-json:compile-validator schema)))
    (validate-json-schema schema arguments (mcp-tool-compiled-input-schema tool))))
