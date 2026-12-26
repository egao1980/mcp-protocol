(in-package #:mcp-protocol/tests)

;;; 0.8.0: fixes from the 2026-12-17 review (#30, #31, #32).

(defun %seconds (fn)
  (let ((start (get-internal-real-time)))
    (funcall fn)
    (/ (- (get-internal-real-time) start) internal-time-units-per-second 1.0)))

(defun %long-uri (n &optional (char #\-))
  (concatenate 'string "file:///" (make-string n :initial-element char)))

(defun %error-code-and-reason (thunk)
  "(code reason) of the MCP-ERROR THUNK signals, or :NO-ERROR."
  (handler-case (progn (funcall thunk) :no-error)
    (mcp-protocol:mcp-error (e)
      (let ((data (mcp-protocol:mcp-error-data e)))
        (list (mcp-protocol:mcp-error-code e)
              (and (hash-table-p data) (gethash "reason" data)))))))

;;; #30: URI template matching stays fast on long URIs

(deftest uri-template-long-uri-is-capped
  (ok (< (%seconds (lambda ()
                     (ok (null (mcp-protocol:match-uri-template
                                "file:///{a}-{b}/x" (%long-uri 100000))))))
         0.5)))

(deftest uri-template-long-uri-without-cap-is-fast
  (let ((mcp-protocol:*mcp-max-uri-length* nil))
    (ok (< (%seconds (lambda ()
                       (ok (null (mcp-protocol:match-uri-template
                                  "file:///{a}-{b}/x" (%long-uri 100000))))))
           1.0))
    (ok (< (%seconds (lambda ()
                       (ok (null (mcp-protocol:match-uri-template
                                  "file:///{path}/x" (%long-uri 100000 #\a))))))
           1.0))))

(deftest uri-template-keeps-greedy-matches
  (ok (equal '(("a" . "p-q") ("b" . "r"))
             (mcp-protocol:match-uri-template "x://{a}-{b}" "x://p-q-r")))
  (ok (equal '(("a" . "pq") ("b" . "r"))
             (mcp-protocol:match-uri-template "x://{a}{b}" "x://pqr")))
  (ok (equal '(("a" . "p/q") ("b" . "r"))
             (mcp-protocol:match-uri-template "x://{+a}/{b}" "x://p/q/r")))
  (ok (equal '(("a" . "p")) (mcp-protocol:match-uri-template "x://{a}/" "x://p/")))
  (ok (null (mcp-protocol:match-uri-template "x://{a}" "x://")))
  (ok (equal '(("a" . "1") ("b" . "2"))
             (mcp-protocol:match-uri-template "f:///{a}-{b}/x" "f:///1-2/x"))))

(deftest long-resource-read-is-refused-fast
  (let ((server (make-instance 'mcp-protocol:mcp-server)))
    (mcp-protocol:register-resource-template
     server (mcp-protocol:make-mcp-resource-template
             "file:///{a}-{b}/x" :handler (lambda (uri vars)
                                           (declare (ignore uri vars))
                                           "x")))
    (ok (< (%seconds
            (lambda ()
              (ok (signals (mcp-protocol:dispatch-mcp-method
                            server "resources/read"
                            (mcp-protocol:json-object "uri" (%long-uri 100000)))
                           'mcp-protocol:mcp-error))))
           0.5))))

;;; #32: tool arguments are validated even when the schema looks trivial

(defun %counting-tool-server (schema)
  (let ((server (make-instance 'mcp-protocol:mcp-server))
        (calls 0))
    (mcp-protocol:register-tool
     server (mcp-protocol:make-mcp-tool
             "t" :input-schema schema
                 :handler (lambda (args)
                            (declare (ignore args))
                            (incf calls)
                            (mcp-protocol:tool-result
                             (list (mcp-protocol:make-text-content "ok"))))))
    (values server (lambda () calls))))

(defun %call-t (server arguments)
  (mcp-protocol:dispatch-mcp-method
   server "tools/call" (mcp-protocol:json-object "name" "t" "arguments" arguments)))

(deftest strict-empty-object-schema-refuses-arguments
  (multiple-value-bind (server calls)
      (%counting-tool-server (mcp-protocol:json-object "type" "object"
                                                       "additionalProperties" nil))
    (ok (equal (list rpc-protocol:+invalid-params+ "inputSchema")
               (%error-code-and-reason
                (lambda () (%call-t server (mcp-protocol:json-object "x" 1))))))
    (ok (= 0 (funcall calls)))
    (ok (hash-table-p (%call-t server (mcp-protocol:json-object))))
    (ok (hash-table-p (%call-t server nil)))
    (ok (= 2 (funcall calls)))))

(deftest-parametrize non-object-arguments-are-refused
    ((schema arguments)
     (:object 42)
     (:object "abc")
     (:object #(1 2))
     (:none 42))
  (multiple-value-bind (server calls)
      (%counting-tool-server (and (eq schema :object)
                                  (mcp-protocol:json-object "type" "object")))
    (ok (equal (list rpc-protocol:+invalid-params+ "inputSchema")
               (%error-code-and-reason (lambda () (%call-t server arguments)))))
    (ok (= 0 (funcall calls)))))

(deftest trivial-schema-still-checks-the-object
  (ok (signals (mcp-protocol:validate-json-schema (mcp-protocol:json-object "type" "object") 42)
               'mcp-protocol:mcp-error))
  (let ((args (mcp-protocol:json-object "a" 1)))
    (ok (eq args (mcp-protocol:validate-json-schema
                  (mcp-protocol:json-object "type" "object") args))))
  (ok (signals (mcp-protocol:validate-json-schema
                (mcp-protocol:json-object "type" "object" "minProperties" 1)
                (mcp-protocol:json-object))
               'mcp-protocol:mcp-error)))

;;; #31: subscription state is per session, bounded and locked

(defun %template-server (&rest initargs)
  (let ((server (apply #'make-instance 'mcp-protocol:mcp-server initargs)))
    (mcp-protocol:register-resource
     server (mcp-protocol:make-mcp-resource "memo://hi" :name "hi"))
    (mcp-protocol:register-resource-template
     server (mcp-protocol:make-mcp-resource-template
             "memo://{id}/body" :handler (lambda (uri vars)
                                          (declare (ignore uri vars))
                                          "x")))
    server))

(defun %listen (server &rest uris)
  (mcp-protocol:dispatch-mcp-method
   server "subscriptions/listen"
   (mcp-protocol:json-object
    "notifications" (mcp-protocol:json-object "toolsListChanged" t
                                              "resourceSubscriptions" (coerce uris 'vector)))))

(defun %subscribe (server uri)
  (mcp-protocol:dispatch-mcp-method server "resources/subscribe"
                                    (mcp-protocol:json-object "uri" uri)))

(deftest listen-state-ends-with-the-session
  (let ((server (%template-server)))
    (mcp-protocol:with-mcp-session (server :a)
      (dotimes (i 10) (%listen server))
      (%subscribe server "memo://hi")
      (let ((subs (mcp-protocol:mcp-server-subscriptions server)))
        (ok (= 10 (length subs)))
        (ok (= 10 (length (remove-duplicates (mapcar #'mcp-protocol:mcp-subscription-id subs)
                                              :test #'equal)))))
      (ok (equal '("memo://hi") (mcp-protocol:mcp-server-resource-subscriptions server)))
      (ok (mcp-protocol:resource-subscribed-p server "memo://hi")))
    (ok (null (mcp-protocol:mcp-server-subscriptions server :a)))
    (ok (null (mcp-protocol:mcp-server-resource-subscriptions server :a)))
    (ok (null (mcp-protocol:resource-subscribed-p server "memo://hi")))))

(deftest listen-subscriptions-are-capped
  (let ((server (%template-server :max-subscriptions 16)))
    (dotimes (i 1000) (%listen server))
    (ok (= 16 (length (mcp-protocol:mcp-server-subscriptions server))))
    (mcp-protocol:end-mcp-session server nil)
    (ok (null (mcp-protocol:mcp-server-subscriptions server)))))

(deftest unknown-uris-are-refused
  (let ((server (%template-server)))
    (ok (equal (list rpc-protocol:+invalid-params+ nil)
               (%error-code-and-reason (lambda () (%subscribe server "nope://x")))))
    (ok (hash-table-p (%subscribe server "memo://hi")))
    (ok (hash-table-p (%subscribe server "memo://7/body")))
    (ok (equal '("memo://7/body" "memo://hi")
               (sort (copy-list (mcp-protocol:mcp-server-resource-subscriptions server))
                     #'string<)))
    ;; listen keeps only the URIs it can serve
    (let ((r (%listen server "memo://hi" "nope://x")))
      (ok (equalp #("memo://hi")
                  (gethash "resourceSubscriptions" (gethash "notifications" r)))))))

(deftest resource-subscriptions-are-capped
  (let ((server (%template-server :max-subscriptions 3)))
    (dotimes (i 3) (%subscribe server (format nil "memo://~d/body" i)))
    (%subscribe server "memo://0/body")           ; already there: not counted twice
    (ok (equal (list rpc-protocol:+invalid-params+ "subscriptionLimit")
               (%error-code-and-reason (lambda () (%subscribe server "memo://9/body")))))
    (ok (= 3 (length (mcp-protocol:mcp-server-resource-subscriptions server))))))

(deftest sessions-are-capped
  (let ((server (%template-server :max-sessions 2)))
    (let ((mcp-protocol:*mcp-session* :a)) (%listen server))
    (let ((mcp-protocol:*mcp-session* :b)) (%listen server))
    (let ((mcp-protocol:*mcp-session* :c))
      (ok (equal (list rpc-protocol:+invalid-params+ "sessionLimit")
                 (%error-code-and-reason (lambda () (%listen server))))))
    (mcp-protocol:end-mcp-session server :a)
    (let ((mcp-protocol:*mcp-session* :c))
      (ok (hash-table-p (%listen server))))))

(deftest log-level-and-version-are-per-session
  (let ((server (%template-server)))
    (let ((mcp-protocol:*mcp-session* :a))
      (mcp-protocol:dispatch-mcp-method server "logging/setLevel"
                                        (mcp-protocol:json-object "level" "error"))
      (mcp-protocol:dispatch-mcp-method
       server "initialize"
       (mcp-protocol:json-object "protocolVersion" mcp-protocol:+mcp-legacy-protocol-version+))
      (ok (null (mcp-protocol:log-level-enabled-p server "info")))
      (ok (equal mcp-protocol:+mcp-legacy-protocol-version+
                 (mcp-protocol:mcp-session-protocol-version server))))
    (let ((mcp-protocol:*mcp-session* :b))
      (ok (mcp-protocol:log-level-enabled-p server "info"))
      (ok (equal mcp-protocol:+mcp-protocol-version+
                 (mcp-protocol:mcp-session-protocol-version server))))
    (ok (null (mcp-protocol:mcp-server-log-level server)))
    (ok (equal mcp-protocol:+mcp-protocol-version+
               (mcp-protocol:mcp-server-protocol-version server)))))

;;; 0.10.0 (#36): a server can tell a live session and hears its end.

(defclass %session-watcher (mcp-protocol:mcp-server)
  ((ended :initform '() :accessor %ended)))

(defmethod mcp-protocol:mcp-session-ended ((server %session-watcher) session)
  ;; outside the server's lock: another thread could ask the same
  (push (list session (mcp-protocol:mcp-session-live-p server session)) (%ended server)))

(deftest session-end-is-seen-once
  (let ((server (make-instance '%session-watcher :name "w" :version "1")))
    (ng (mcp-protocol:mcp-session-live-p server :a) "not before initialize")
    (let ((mcp-protocol:*mcp-session* :a))
      (mcp-protocol:mcp-initialize server :protocol-version "2025-11-25")
      (ok (mcp-protocol:mcp-session-live-p server) "the current session by default"))
    (ng (mcp-protocol:mcp-session-live-p server :b))
    (mcp-protocol:end-mcp-session server :a)
    (ng (mcp-protocol:mcp-session-live-p server :a))
    (mcp-protocol:end-mcp-session server :a)
    (mcp-protocol:end-mcp-session server :b)
    (ok (equal '((:a nil)) (%ended server))
        "one call, after the state is gone; none for a session that was not live")))

(deftest-parametrize modern-versions
    ((version modern)
     ("2026-07-28" t) ("2027-01-01" t) ("2025-11-25" nil) (nil nil))
  (ok (eq modern (mcp-protocol:modern-protocol-version-p version))))

(deftest concurrent-subscribers-leave-a-consistent-table
  (let* ((server (%template-server))
         (threads
           (loop for k below 8
                 collect (let ((k k))
                           (concurrency-protocol:make-thread
                            (lambda ()
                              (let ((mcp-protocol:*mcp-session* k))
                                (dotimes (i 50)
                                  (%subscribe server (format nil "memo://~d-~d/body" k i))
                                  (%listen server "memo://hi")
                                  (mcp-protocol:register-tool
                                   server (mcp-protocol:make-mcp-tool
                                           (format nil "t~d-~d" k i)))
                                  (mcp-protocol:list-tools server))
                                t))
                            :name (format nil "subscriber ~d" k))))))
    (ok (every (lambda (th) (eq t (concurrency-protocol:join-thread th))) threads))
    (ok (loop for k below 8
              always (= 50 (length (mcp-protocol:mcp-server-resource-subscriptions server k)))))
    (ok (loop for k below 8
              always (= 50 (length (mcp-protocol:mcp-server-subscriptions server k)))))
    (ok (= 400 (length (mcp-protocol:list-tools server))))
    (dotimes (k 8) (mcp-protocol:end-mcp-session server k))
    (ok (null (mcp-protocol:resource-subscribed-p server "memo://0-0/body")))))
