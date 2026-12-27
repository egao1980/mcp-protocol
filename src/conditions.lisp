(in-package #:mcp-protocol)

;;; Conditions + restarts (pathlib shape).
;;;
;;; MCP-INPUT-REQUIRED is a non-error control condition (MRTR). PROVIDE-INPUT
;;; resumes with a result; DECLINE-INPUT raises MCP-ERROR. Unhandled SIGNAL
;;; still maps to resultType=input_required via the existing handler-case.

(define-condition mcp-error (error)
  ((message :initarg :message :reader mcp-error-message :initform "MCP error")
   (code :initarg :code :reader mcp-error-code :initform -32603)
   (data :initarg :data :reader mcp-error-data :initform nil)
   (cause :initarg :cause :reader mcp-error-cause :initform nil))
  (:report (lambda (c s)
             (format s "~A~@[ [~A]~]" (mcp-error-message c) (mcp-error-code c)))))

(define-condition mcp-missing-backend (mcp-error) ()
  (:report (lambda (c s)
             (format s "mcp backend missing~@[: ~A~]" (mcp-error-message c)))))

(define-condition mcp-unknown-tool (mcp-error)
  ((name :initarg :name :reader mcp-unknown-tool-name :initform nil))
  (:report (lambda (c s)
             (format s "unknown MCP tool~@[ ~s~]~@[: ~A~]"
                     (mcp-unknown-tool-name c)
                     (mcp-error-message c)))))

;;; 0.12.0 (#25). Code -32800 is RequestCancelled of the Language Server Protocol;
;;; MCP names none, as a client ignores the answer to a request it cancelled.
(define-condition mcp-request-cancelled (mcp-error event-protocol:event-canceled)
  ((id :initarg :id :reader mcp-request-cancelled-id :initform nil)
   (reason :initarg :reason :reader mcp-request-cancelled-reason :initform nil
           :documentation "The client's text, or NIL. Untrusted."))
  (:default-initargs :code -32800 :message "request cancelled")
  (:report (lambda (c s)
             (format s "MCP request ~S cancelled~@[: ~A~]"
                     (mcp-request-cancelled-id c) (mcp-request-cancelled-reason c))))
  (:documentation "The reason of *MCP-CANCEL-TOKEN* once the client cancelled the request."))

(define-condition mcp-input-required (condition)
  ((input-requests :initarg :input-requests :reader mcp-input-required-requests
                   :initform nil)
   (request-state :initarg :request-state :reader mcp-input-required-state
                  :initform nil))
  (:report (lambda (c s)
             (format s "MCP input required~@[ (~A)~]"
                     (mcp-input-required-state c))))
  (:documentation
   "Signaled by a server handler to return resultType=input_required (MRTR)."))

;;; --- restart helpers -------------------------------------------------------

(defun call-with-mcp-restarts (thunk)
  "Establish RETRY / USE-VALUE around THUNK."
  (tagbody
   :retry
     (return-from call-with-mcp-restarts
       (restart-case (funcall thunk)
         (retry ()
           :report "Retry the MCP operation"
           (go :retry))
         (use-value (value)
           :report "Use a supplied value instead"
           :interactive (lambda ()
                          (format *query-io* "Value to use: ")
                          (force-output *query-io*)
                          (list (read *query-io*)))
           value)))))

(defmacro with-mcp-restarts (&body body)
  `(call-with-mcp-restarts (lambda () ,@body)))

(defmacro with-mcp-errors-as-rpc-errors (() &body body)
  "Run BODY; an MCP-ERROR in it is signalled as the RPC-PROTOCOL:RPC-ERROR a peer
gets: its message, code (-32603 when it has none) and data. For a handler that
calls DISPATCH-MCP-METHOD without SERVE-MCP (0.13.0, #51)."
  `(handler-case (progn ,@body)
     (mcp-error (c)
       (error 'rpc-protocol:rpc-error
              :message (or (mcp-error-message c) "mcp error")
              :code (or (mcp-error-code c) rpc-protocol:+internal-error+)
              :data (mcp-error-data c)))))

(defun %signal-as-mcp-error (c)
  "Signal the RPC-ERROR C, the peer's answer or the transport's, as an MCP-ERROR."
  (error 'mcp-error
         :message (rpc-protocol:rpc-error-message c)
         :code (rpc-protocol:rpc-error-code c)
         :data (rpc-protocol:rpc-error-data c)
         :cause c))

(defun invoke-retry (&optional condition)
  (let ((r (find-restart 'retry condition)))
    (when r (invoke-restart r))))

(defun invoke-use-value (value &optional condition)
  (let ((r (find-restart 'use-value condition)))
    (when r (invoke-restart r value))))

(defun invoke-provide-input (value &optional condition)
  (let ((r (find-restart 'provide-input condition)))
    (when r (invoke-restart r value))))

(defun invoke-decline-input (&optional condition)
  (let ((r (find-restart 'decline-input condition)))
    (when r (invoke-restart r))))

(defun invoke-skip (&optional condition)
  (let ((r (find-restart 'skip condition)))
    (when r (invoke-restart r))))

(defgeneric mcp-retryable-p (condition)
  (:documentation
   "0.7.0 (#19): true when CONDITION may succeed if the operation is sent again.
Default NIL: an MCP-ERROR a server or handler returned (a refusal, bad
arguments, the MRTR round limit) fails the same way on a retry. MCP-TIMEOUT
is retryable. Add a method for a transport's own transient errors.")
  (:method ((condition t)) nil))

(defun auto-retry (condition)
  "Handler: invoke RETRY when CONDITION is MCP-RETRYABLE-P; otherwise decline.
No bound of its own: WITH-AUTO-RETRY adds one."
  (when (and (mcp-retryable-p condition) (find-restart 'retry condition))
    (invoke-retry condition)))

(defun auto-decline-input (condition)
  (when (find-restart 'decline-input condition)
    (invoke-decline-input condition)))

(defun call-with-auto-retry (thunk &key (max 3) (test #'mcp-retryable-p))
  "Call THUNK inside RETRY / USE-VALUE. An MCP-ERROR for which TEST is true is
retried, at most MAX times in all; then, or when TEST is false, the handler
declines and the error goes on to outer handlers."
  (check-type max (integer 0))
  (let ((retries 0))
    (handler-bind ((mcp-error
                     (lambda (c)
                       (when (and (< retries max)
                                  (funcall test c)
                                  (find-restart 'retry c))
                         (incf retries)
                         (invoke-retry c)))))
      (call-with-mcp-restarts thunk))))

(defmacro with-auto-retry ((&rest options &key max test) &body body)
  "0.7.0 (#19): (with-auto-retry (&key (max 3) (test #'mcp-retryable-p)) body…).
See CALL-WITH-AUTO-RETRY."
  (declare (ignore max test))
  `(call-with-auto-retry (lambda () ,@body) ,@options))

(defun %signal-input-required (&key input-requests request-state)
  "Signal MCP-INPUT-REQUIRED; MCP-ERROR when no handler answers it. Both
restarts are there for either."
  (restart-case
      (progn
        (signal 'mcp-input-required
                :input-requests input-requests
                :request-state request-state)
        (error 'mcp-error
               :message "input required, and nobody answered"
               :code rpc-protocol:+internal-error+
               :data (json-object "inputRequests" input-requests)))
    (provide-input (result)
      :report "Supply the host/client result and continue"
      :interactive (lambda ()
                     (format *query-io* "Input result: ")
                     (force-output *query-io*)
                     (list (read *query-io*)))
      result)
    (decline-input ()
      :report "Decline the input request"
      (error 'mcp-error
             :message "input declined"
             :code rpc-protocol:+internal-error+))))
