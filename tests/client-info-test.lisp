(in-package #:mcp-protocol/tests)

;;; 0.13.0 (#39): what a handler knows of the client, and asking an older client

(defun %said-meta (&optional (capabilities (%obj "elicitation" (%obj))))
  (%obj "io.modelcontextprotocol/protocolVersion" "2026-07-28"
        "io.modelcontextprotocol/clientInfo" (%obj "name" "modern-client" "version" "2")
        "io.modelcontextprotocol/clientCapabilities" capabilities))

(defun %initialize (server &key (capabilities (%obj "elicitation" (%obj))))
  (mcp-protocol:dispatch-mcp-method
   server "initialize"
   (%obj "protocolVersion" "2025-11-25" "capabilities" capabilities
         "clientInfo" (%obj "name" "old-client" "version" "1"))))

(defun %ask (server &optional meta)
  "The text of a tools/call of the tool of %ASKING-SERVER through the dispatch."
  (%content-text (mcp-protocol:dispatch-mcp-method
                  server "tools/call" (%obj "name" "ask" "_meta" (or meta :omit)))))

(defun %client-line (server)
  (format nil "~a ~a ~a"
          (mcp-protocol:param (mcp-protocol:mcp-session-client-info server) "name")
          (hash-table-p (mcp-protocol:param (mcp-protocol:mcp-session-client-capabilities server)
                                            "elicitation"))
          (mcp-protocol:mcp-client-can-p "elicitation")))

(deftest a-handler-knows-its-client
  (let (server)
    (setf server (%asking-server (lambda () (%client-line server))))
    (ok (equal "NIL NIL NIL" (%ask server)))
    (%initialize server)
    (ok (equal "old-client T NIL" (%ask server)) "no way to send it a request")
    (let ((mcp-protocol:*mcp-requester* (constantly nil)))
      (ok (equal "old-client T T" (%ask server))))
    (ok (equal "modern-client T T" (%ask server (%said-meta))))
    (ok (equal "modern-client NIL NIL" (%ask server (%said-meta (%obj "roots" (%obj)))))
        "a request of 2026-07-28 speaks for itself")
    (ok (equal "old-client T NIL" (%client-line server)) "outside a request")
    (mcp-protocol:end-mcp-session server)
    (ok (null (mcp-protocol:mcp-session-client-info server)))))

(deftest clients-of-two-sessions
  (let ((server (%asking-server (constantly "x"))))
    (let ((mcp-protocol:*mcp-session* "a")) (%initialize server))
    (ok (equal "old-client"
               (mcp-protocol:param (mcp-protocol:mcp-session-client-info server "a") "name")))
    (ok (null (mcp-protocol:mcp-session-client-info server "b")))))

(defun %eliciting-server ()
  (%asking-server
   (lambda ()
     (gethash "action" (mcp-protocol:request-elicitation
                        (mcp-protocol:make-mcp-elicit-request
                         "Sure?" :requested-schema (%obj "type" "object")))))))

(deftest an-older-client-is-sent-a-request
  (let* ((server (%eliciting-server))
         (asked '())
         (mcp-protocol:*mcp-requester* (lambda (method params)
                                         (push (cons method params) asked)
                                         (%obj "action" "accept"))))
    (%initialize server)
    (ok (equal "accept" (%ask server)))
    (destructuring-bind (method . params) (first asked)
      (ok (equal "elicitation/create" method))
      (ok (equal '("form" "Sure?")
                 (list (gethash "mode" params) (gethash "message" params))))
      (ok (hash-table-p (gethash "requestedSchema" params)))
      (ok (null (nth-value 1 (gethash "url" params)))))))

(deftest an-older-client-answers-with-an-error
  (let* ((server (%eliciting-server))
         (mcp-protocol:*mcp-requester*
           (lambda (method params)
             (declare (ignore method params))
             (error 'rpc-protocol:rpc-error :code -32601 :message "no"))))
    (%initialize server)
    (ok (eql -32601 (handler-case (%ask server)
                      (mcp-protocol:mcp-error (e) (mcp-protocol:mcp-error-code e)))))))

(deftest who-is-not-sent-a-request
  (let ((server (%eliciting-server))
        (mcp-protocol:*mcp-requester* (lambda (method params)
                                        (declare (ignore params))
                                        (error "asked for ~a" method))))
    (flet ((result-type (meta)
             (gethash "resultType"
                      (mcp-protocol:dispatch-mcp-method
                       server "tools/call" (%obj "name" "ask" "_meta" (or meta :omit))))))
      (%initialize server)
      (ok (equal "input_required" (result-type (%said-meta))) "2026-07-28: input requests")
      (%initialize server :capabilities (%obj))
      (ok (equal "input_required" (result-type nil)) "the capability is not declared"))))

(deftest elicit-request-readers
  (let ((request (mcp-protocol:make-mcp-elicit-request
                  "Open it" :mode "url" :url "https://example.invalid/" :elicitation-id "e1")))
    (ok (equal '("url" "Open it" nil "https://example.invalid/" "e1")
               (list (mcp-protocol:mcp-elicit-request-mode request)
                     (mcp-protocol:mcp-elicit-request-message request)
                     (mcp-protocol:mcp-elicit-request-schema request)
                     (mcp-protocol:mcp-elicit-request-url request)
                     (mcp-protocol:mcp-elicit-request-id request))))))
