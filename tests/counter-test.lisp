(in-package #:mcp-protocol/tests)

;;; 0.7.1 (#26): client-chosen request ids are drawn atomically on every Lisp.

(deftest request-ids-distinct-across-threads
  (let* ((client (make-instance 'mcp-protocol:mcp-client))
         (threads 8)
         (per-thread 1000)
         (results (make-array threads :initial-element nil))
         (workers
           (loop for i below threads
                 collect (let ((i i))
                           (bt:make-thread
                            (lambda ()
                              (setf (aref results i)
                                    (loop repeat per-thread
                                          collect (mcp-protocol::%next-client-request-id client))))
                            :name (format nil "mcp-id-~d" i))))))
    (mapc #'bt:join-thread workers)
    (let ((seen (make-hash-table :test #'equal))
          (total 0))
      (loop for ids across results
            do (dolist (id ids)
                 (incf total)
                 (setf (gethash id seen) t)))
      (ok (= (* threads per-thread) total))
      (ok (= (* threads per-thread) (hash-table-count seen)))
      (ok (= (* threads per-thread) (mcp-protocol::mcp-client-request-counter client)))
      (ok (gethash "mcp-1" seen))
      (ok (gethash (format nil "mcp-~d" (* threads per-thread)) seen)))))
