(in-package #:mcp-protocol/tests)

;;; 0.13.0 (#50): log lines and spans

(defmacro with-log-text ((text) &body body)
  "BODY with (TEXT) → what it logged so far, INFO and up."
  (let ((stream (gensym "STREAM")) (seen (gensym "SEEN")))
    `(let* ((,stream (make-string-output-stream))
            (,seen "")
            (log-protocol:*log-backend* (log-protocol:make-stream-log-backend :stream ,stream))
            (log-protocol:*log-level* :info)
            (log-protocol:*log-async* nil))
       (flet ((,text ()
                (setf ,seen (concatenate 'string ,seen (get-output-stream-string ,stream)))))
         ,@body))))

(defmacro with-spans ((spans) &body body)
  "BODY with a recording telemetry backend; (SPANS) is what it has so far."
  `(let ((telemetry-protocol:*telemetry-backend*
           (telemetry-protocol:make-recording-telemetry-backend)))
     (flet ((,spans ()
              (telemetry-protocol:recorded-spans telemetry-protocol:*telemetry-backend*)))
       ,@body)))

(defun %spans-of (spans kind name)
  (remove-if-not (lambda (span)
                   (and (eq kind (telemetry-protocol:telemetry-span-kind span))
                        (equal name (telemetry-protocol:telemetry-span-name span))))
                 spans))

(defun %printed (span)
  "The attributes of SPAN and of its events, printed."
  (prin1-to-string
   (cons (telemetry-protocol:telemetry-span-attributes span)
         (mapcar #'telemetry-protocol:telemetry-event-attributes
                 (telemetry-protocol:telemetry-span-events span)))))

(defun %secret-error (&rest args)
  (declare (ignore args))
  (error "no user s3cr3t"))

(deftest a-failed-tool-is-logged
  (with-log-text (text)
    (let ((mcp-protocol:*mcp-request-id* 7))
      (%call-ask (%asking-server #'%secret-error)))
    (ok (search "tool failed" (text)))
    (ok (search "tool=ask" (text)))
    (ok (search "id=7" (text)))
    (ok (search "SIMPLE-ERROR" (text)))
    (ng (search "s3cr3t" (text)))))

(deftest-parametrize a-failed-notification-handler-is-logged
    ((initarg method handler)
     (:on-tools-changed "notifications/tools/list_changed" "on-tools-changed")
     (:log-handler "notifications/message" "log-handler")
     (:progress-handler "notifications/progress" "progress-handler")
     (:notification-hook "notifications/other" "notification-hook"))
  (with-log-text (text)
    (ok (mcp-protocol:mcp-client-handle-notification
         (make-instance 'mcp-protocol:mcp-client initarg #'%secret-error)
         method (%obj "level" "info" "data" "x" "progress" 1 "progressToken" "t")))
    (ok (search (format nil "handler=~a" handler) (text)))
    (ok (search method (text)))
    (ok (search "SIMPLE-ERROR" (text)))
    (ng (search "s3cr3t" (text)))))

(deftest a-refused-discover-is-logged
  (with-log-text (text)
    (mcp-protocol:mcp-initialize (%flaky-client :legacy t))
    (ok (search "server/discover refused" (text)))
    (ok (search "code=-32601" (text)))))

(defclass deaf-transport (flaky-transport) ()
  (:documentation "Takes no notification."))

(defmethod rpc-protocol:backend-rpc-notify ((transport deaf-transport) method params)
  (declare (ignore method params))
  (error 'rpc-protocol:rpc-transport-error :message "s3cr3t gone"))

(deftest a-cancel-not-sent-is-logged
  (with-log-text (text)
    (let ((client (make-instance
                   'mcp-protocol:mcp-client
                   :transport (make-instance
                               'deaf-transport :server (%echo-server)
                               :failures '((rpc-protocol:rpc-timeout :message "no reply"))))))
      (ok (signals (mcp-protocol:list-tools client :timeout 60) 'mcp-protocol:mcp-timeout))
      (ok (search "not sent" (text)))
      (ok (search "id=mcp-1" (text)))
      (ng (search "s3cr3t" (text))))))

(deftest one-span-per-call-and-side
  (with-spans (spans)
    (let ((client (%wired)))
      (mcp-protocol:mcp-initialize client)
      (mcp-protocol:call-tool client "echo" (%obj "msg" "s3cr3t") :timeout 5)
      (dolist (kind '(:client :server))
        (ok (= 1 (length (%spans-of (spans) kind "server/discover"))))
        (let ((calls (%spans-of (spans) kind "tools/call echo")))
          (ok (= 1 (length calls)))
          (ok (search "\"mcp.method.name\" \"tools/call\"" (%printed (first calls))))
          (ok (search "2026-07-28" (%printed (first calls))))))
      (ok (search "\"mcp-1\"" (%printed (first (%spans-of (spans) :client "tools/call echo")))))
      (ok (notany (lambda (span) (search "s3cr3t" (%printed span))) (spans))))))

(deftest spans-of-failures
  (with-spans (spans)
    (let ((server (%asking-server #'%secret-error))
          (telemetry-protocol:*record-exception-messages* t))
      (mcp-protocol:register-prompt
       server (mcp-protocol:make-mcp-prompt "p" :handler #'%secret-error))
      (mcp-protocol:dispatch-mcp-method server "tools/call" (%obj "name" "ask"))
      (handler-case (mcp-protocol:dispatch-mcp-method server "prompts/get" (%obj "name" "p"))
        (error () nil))
      (let ((tool (first (%spans-of (spans) :server "tools/call ask")))
            (prompt (first (%spans-of (spans) :server "prompts/get"))))
        (ok (search "tool_error" (%printed tool)))
        (ok (eq :error (telemetry-protocol:telemetry-span-status prompt)))
        (ok (search "exception.type" (%printed prompt)))
        (ng (search "s3cr3t" (%printed prompt)))))))
