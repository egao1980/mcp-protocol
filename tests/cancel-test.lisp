(in-package #:mcp-protocol/tests)

;;; 0.12.0 (#25): a running tool sees notifications/cancelled. A transport binds
;;; *MCP-REQUEST-ID* and *MCP-SESSION*; the tests do it by hand, one thread per
;;; request, as a concurrent transport would.

(defun cancel-server (function)
  (let ((server (make-instance 'mcp-protocol:mcp-server :name "cancel" :version "1")))
    (mcp-protocol:register-tool
     server (make-instance 'mcp-protocol:mcp-tool
                           :name "work"
                           :handler (lambda (arguments) (declare (ignore arguments)) (funcall function))))
    server))

(defun request (server method params &key id session)
  (let ((mcp-protocol:*mcp-request-id* id) (mcp-protocol:*mcp-session* session))
    (mcp-protocol:dispatch-mcp-method server method params)))

(defun call-work (server &key id session)
  (request server "tools/call"
           (mcp-protocol:json-object "name" "work" "arguments" (mcp-protocol:json-object))
           :id id :session session))

(defun cancel-request (server id &key session (reason "user gave up"))
  (request server "notifications/cancelled"
           (mcp-protocol:json-object "requestId" id "reason" reason) :session session))

(defun first-text (result)
  (gethash "text" (elt (gethash "content" result) 0)))

(defun call-with-work (function &key (id 7) session (tool (lambda () (work-until-cancelled))))
  "Run the tool in a thread as request ID, call FUNCTION of the server once it
runs. → the call's result, or the condition it signalled."
  (let* ((started (bt:make-semaphore))
         (server (cancel-server (lambda ()
                                  (bt:signal-semaphore started)
                                  (funcall tool))))
         (result nil)
         (thread (bt:make-thread
                  (lambda ()
                    (setf result (handler-case (call-work server :id id :session session)
                                   (error (e) e))))
                  :name "mcp cancel test")))
    (bt:wait-on-semaphore started :timeout 10)
    (funcall function server)
    (bt:join-thread thread)
    result))

(defun work-until-cancelled (&optional (seconds 5))
  "Poll like a long tool. \"cancelled\", or \"done\" after SECONDS."
  (loop repeat (ceiling seconds 0.01)
        do (when (mcp-protocol:mcp-request-cancelled-p)
             (return "cancelled"))
           (sleep 0.01)
        finally (return "done")))

(deftest running-tool-sees-the-cancel
  (dolist (id '(7 "req-7"))
    (ok (equal "cancelled" (first-text (call-with-work (lambda (server) (cancel-request server id))
                                                       :id id)))
        (format nil "id ~S" id))))

(deftest cancel-reaches-only-its-request
  (flet ((short () (work-until-cancelled 0.3)))
    (ok (equal "done" (first-text (call-with-work (lambda (server) (cancel-request server 8))
                                                  :id 7 :tool #'short)))
        "another id")
    (ok (equal "done" (first-text (call-with-work (lambda (server) (cancel-request server "7"))
                                                  :id 7 :tool #'short)))
        "the string \"7\" is not the number 7")
    (ok (equal "done" (first-text (call-with-work
                                   (lambda (server) (cancel-request server 7 :session "other"))
                                   :id 7 :session "mine" :tool #'short)))
        "the same id of another session")
    (ok (equal "cancelled" (first-text (call-with-work
                                        (lambda (server) (cancel-request server 7 :session "mine"))
                                        :id 7 :session "mine")))
        "its own session")))

(deftest check-mcp-cancelled-ends-the-tool
  (let ((c (call-with-work (lambda (server) (cancel-request server 7))
                           :tool (lambda ()
                                   (loop repeat 500
                                         do (mcp-protocol:check-mcp-cancelled) (sleep 0.01))
                                   "done"))))
    (ok (typep c 'mcp-protocol:mcp-request-cancelled) "not wrapped in a tool result")
    (ok (typep c 'event-protocol:event-canceled))
    (ok (typep c 'mcp-protocol:mcp-error))
    (ok (eql 7 (mcp-protocol:mcp-request-cancelled-id c)))
    (ok (equal "user gave up" (mcp-protocol:mcp-request-cancelled-reason c)))
    (ok (eql -32800 (mcp-protocol:mcp-error-code c)))
    (ok (search "user gave up" (princ-to-string c)))))

(deftest cancel-token-runs-callbacks
  (let ((seen nil))
    (call-with-work (lambda (server) (cancel-request server 7))
                    :tool (lambda ()
                            (event-protocol:on-cancel mcp-protocol:*mcp-cancel-token*
                                                      (lambda (reason) (setf seen reason)))
                            (work-until-cancelled)))
    (ok (typep seen 'mcp-protocol:mcp-request-cancelled) "ON-CANCEL of the request's token")))

(deftest cancel-without-a-request
  (ok (null mcp-protocol:*mcp-cancel-token*))
  (ok (not (mcp-protocol:mcp-request-cancelled-p)))
  (ok (null (mcp-protocol:check-mcp-cancelled)))
  (let ((server (cancel-server (lambda ()
                                 (if mcp-protocol:*mcp-cancel-token* "token" "none")))))
    (ok (equal "none" (first-text (call-work server)))
        "a transport that names no request id: nothing to cancel")
    (ok (equal "token" (first-text (call-work server :id 1))))
    (ok (cancel-request server 1) "a finished request: ignored")
    (ok (cancel-request server nil) "no id: ignored")
    (ok (equal "token" (first-text (call-work server :id 2))) "other requests go on")))

(deftest a-cancel-that-came-first-counts
  ;; a concurrent transport may dispatch the cancel before the request's thread runs
  (let ((server (cancel-server (lambda () (work-until-cancelled 0.1)))))
    (flet ((text (&rest keys) (first-text (apply #'call-work server keys))))
      (cancel-request server 1 :session "a")
      (ok (equal "done" (text :id 1 :session "b")) "not for another session")
      (ok (equal "cancelled" (text :id 1 :session "a")))
      (ok (equal "done" (text :id 1 :session "a")) "used up")
      (cancel-request server 2 :session "a")
      (mcp-protocol:end-mcp-session server "a")
      (ok (equal "done" (text :id 2 :session "a")) "gone with its session")
      (loop for id from 100 to 200 do (cancel-request server id))
      (ok (equal "done" (text :id 100)) "only the last few are kept")
      (ok (equal "cancelled" (text :id 200))))))

(deftest reused-id-of-a-running-request
  ;; a client must not reuse an id; one that does leaves the older request cancelable
  (let* ((depth 0)
         (server nil))
    (setf server (cancel-server
                  (lambda ()
                    (case (incf depth)
                      (1 (call-work server :id 7) ; same id, comes and goes
                       (cancel-request server 7)
                       (if (mcp-protocol:mcp-request-cancelled-p) "cancelled" "missed"))
                      (t "inner")))))
    (ok (equal "cancelled" (first-text (call-work server :id 7))))))
