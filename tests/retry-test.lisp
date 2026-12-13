(in-package #:mcp-protocol/tests)

;;; 0.7.0 (#19): WITH-AUTO-RETRY retries only retryable errors, at most MAX times.

(defun %timeout-error ()
  (make-condition 'mcp-protocol:mcp-timeout
                  :method "tools/call" :seconds 1 :message "timed out"))

(defun %plain-error ()
  (make-condition 'mcp-protocol:mcp-error :message "refused" :code -32603))

(defmacro %counting-runs ((runs) form)
  "Run FORM; → (values RESULT-OR-CONDITION RUNS)."
  `(let ((,runs 0))
     (values (handler-case ,form
               (mcp-protocol:mcp-error (e) e))
             ,runs)))

(deftest-parametrize retryable-p-by-kind
  ((condition expected)
   ((%timeout-error) t)
   ((%plain-error) nil)
   ((make-condition 'mcp-protocol:mcp-unknown-tool :name "x") nil))
  (ok (eq expected (and (mcp-protocol:mcp-retryable-p condition) t))))

(deftest auto-retry-plain-error-runs-once
  (multiple-value-bind (result runs)
      (%counting-runs (runs)
        (mcp-protocol:with-auto-retry ()
          (incf runs)
          (error (%plain-error))))
    (ok (= 1 runs))
    (ok (typep result 'mcp-protocol:mcp-error))
    (ng (typep result 'mcp-protocol:mcp-timeout))))

(deftest-parametrize auto-retry-timeout-bounded
  ((options runs-expected)
   (nil 4)
   ('(:max 1) 2)
   ('(:max 0) 1))
  (multiple-value-bind (result runs)
      (%counting-runs (runs)
        (apply #'mcp-protocol:call-with-auto-retry
               (lambda ()
                 (incf runs)
                 (error (%timeout-error)))
               options))
    (ok (= runs-expected runs))
    (ok (typep result 'mcp-protocol:mcp-timeout))))

(deftest auto-retry-timeout-then-success
  (multiple-value-bind (result runs)
      (%counting-runs (runs)
        (mcp-protocol:with-auto-retry (:max 3)
          (if (< (incf runs) 3)
              (error (%timeout-error))
              :done)))
    (ok (eq :done result))
    (ok (= 3 runs))))

(deftest auto-retry-custom-test
  (multiple-value-bind (result runs)
      (%counting-runs (runs)
        (mcp-protocol:with-auto-retry (:max 2 :test (constantly t))
          (incf runs)
          (error (%plain-error))))
    (ok (= 3 runs))
    (ok (typep result 'mcp-protocol:mcp-error))))

(deftest auto-retry-over-the-wire
  "An unknown tool's error comes back once. A timed-out tools/call is sent
again (a fresh id), MAX times. (The unknown tool goes first: the server is
busy with \"slow\" for seconds after.)"
  (with-wired-client (client server)
    (let ((ids '()) (errors 0))
      (ok (signals (mcp-protocol:with-auto-retry ()
                     (handler-bind ((mcp-protocol:mcp-error (lambda (e) (declare (ignore e)) (incf errors))))
                       (mcp-protocol:call-tool client "no_such_tool" (%obj) :timeout 5)))
                   'mcp-protocol:mcp-error))
      (ok (= 1 errors))
      (ok (signals (mcp-protocol:with-auto-retry (:max 1)
                     (handler-bind ((mcp-protocol:mcp-timeout
                                      (lambda (e) (push (mcp-protocol:mcp-timeout-request-id e) ids))))
                       (mcp-protocol:call-tool client "slow" (%obj) :timeout 0.3)))
                   'mcp-protocol:mcp-timeout))
      (ok (= 2 (length ids)))
      (ok (= 2 (length (remove-duplicates ids :test #'equal)))))))

(deftest auto-retry-handler-declines-plain-error
  (let ((runs 0))
    (ok (signals
         (handler-bind ((mcp-protocol:mcp-error #'mcp-protocol:auto-retry))
           (mcp-protocol:with-mcp-restarts
             (when (> (incf runs) 5)
               (error "looped"))
             (error (%plain-error))))
         'mcp-protocol:mcp-error))
    (ok (= 1 runs))))

(deftest auto-retry-bad-max
  (ok (signals (mcp-protocol:call-with-auto-retry (lambda () :x) :max -1)
               'type-error)))
