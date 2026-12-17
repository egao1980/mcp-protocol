(in-package #:mcp-protocol/tests)

;;; 0.9.0 (#34): a host that gets a typed sampling request reads every field
;;; through exported readers.

(deftest sampling-request-readers-exported
  (let* ((msg (make-instance 'mcp-protocol:mcp-sampling-message
                             :role "assistant" :content "hi"))
         (prefs (make-instance 'mcp-protocol:mcp-model-preferences
                               :hints '("claude") :cost-priority 0.2
                               :speed-priority 0.5 :intelligence-priority 0.9))
         (req (mcp-protocol:make-mcp-sampling-request
               (list msg)
               :model-preferences prefs :system-prompt "be brief"
               :max-tokens 64 :include-context "none" :temperature 0.3
               :stop-sequences '("END") :metadata '(:k 1)
               :tools '(:tool) :tool-choice "auto")))
    (testing "request"
      (ok (equal (list msg) (mcp-protocol:mcp-sampling-request-messages req)))
      (ok (eq prefs (mcp-protocol:mcp-sampling-request-model-preferences req)))
      (ok (equal "be brief" (mcp-protocol:mcp-sampling-request-system-prompt req)))
      (ok (eql 64 (mcp-protocol:mcp-sampling-request-max-tokens req)))
      (ok (equal "none" (mcp-protocol:mcp-sampling-request-include-context req)))
      (ok (eql 0.3 (mcp-protocol:mcp-sampling-request-temperature req)))
      (ok (equal '("END") (mcp-protocol:mcp-sampling-request-stop-sequences req)))
      (ok (equal '(:k 1) (mcp-protocol:mcp-sampling-request-metadata req)))
      (ok (equal '(:tool) (mcp-protocol:mcp-sampling-request-tools req)))
      (ok (equal "auto" (mcp-protocol:mcp-sampling-request-tool-choice req))))
    (testing "message"
      (ok (equal "assistant" (mcp-protocol:mcp-sampling-message-role msg)))
      (ok (equal "hi" (mcp-protocol:mcp-sampling-message-content msg)))
      (ok (equal "user" (mcp-protocol:mcp-sampling-message-role
                         (make-instance 'mcp-protocol:mcp-sampling-message
                                        :content "x")))))
    (testing "model preferences"
      (ok (equal '("claude") (mcp-protocol:mcp-model-preferences-hints prefs)))
      (ok (eql 0.2 (mcp-protocol:mcp-model-preferences-cost-priority prefs)))
      (ok (eql 0.5 (mcp-protocol:mcp-model-preferences-speed-priority prefs)))
      (ok (eql 0.9 (mcp-protocol:mcp-model-preferences-intelligence-priority prefs))))
    (testing "defaults"
      (let ((bare (mcp-protocol:make-mcp-sampling-request '())))
        (ok (null (mcp-protocol:mcp-sampling-request-model-preferences bare)))
        (ok (null (mcp-protocol:mcp-sampling-request-tools bare)))))))
