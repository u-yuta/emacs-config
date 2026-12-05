;;; herdr-agents-prompt-test.el --- Prompt tests -*- lexical-binding: t; -*-
(require 'ert)
(require 'herdr-agents-prompt)

(defun herdr-agents-prompt-test--agent (&optional status path)
  `((pane_id . "p1") (agent . "pi") (agent_status . ,(or status "idle"))
    (agent_session . ((kind . "path") (value . ,(or path "/tmp/session"))))))

(ert-deftest herdr-agents-prompt-test-send ()
  (dolist (status '("idle" "done" "working" "blocked" "unknown"))
    (with-temp-buffer
      (herdr-agents-prompt-mode)
      (setq herdr-agents-prompt--pane "p1"
            herdr-agents-prompt--path "/tmp/session")
      (cl-letf (((symbol-function 'herdr-agents-prompt--latest)
                 (lambda (_) "Previous response")))
        (herdr-agents-prompt--render (herdr-agents-prompt-test--agent) "Preview"))
      (insert "Request\nwith $special characters")
      (let (sent)
        (cl-letf (((symbol-function 'herdr-agents--run)
                   (lambda (args callback &optional _failure)
                     (if (equal (cadr args) "get")
                         (funcall callback
                                  `((result . ((agent . ,(herdr-agents-prompt-test--agent status))))))
                       (setq sent args)
                       ;; Do not complete the submission or kill the test buffer.
                       ))) )
          (herdr-agents-prompt-send)
          (should (eq (not (null sent)) (not (null (member status '("idle" "done"))))))
          (when sent
            (should (equal sent '("agent" "prompt" "p1" "Request\nwith $special characters")))))))))

(ert-deftest herdr-agents-prompt-test-context-and-identity ()
  (with-temp-buffer
    (herdr-agents-prompt-mode)
    (setq herdr-agents-prompt--pane "p1" herdr-agents-prompt--path "/tmp/session")
    (cl-letf (((symbol-function 'herdr-agents-prompt--latest) (lambda (_) "Response")))
      (herdr-agents-prompt--render (herdr-agents-prompt-test--agent) "Preview")
      (insert "Draft")
      (herdr-agents-prompt--render (herdr-agents-prompt-test--agent) "Updated")
      (should (equal (herdr-agents-prompt--text) "Draft"))
      (goto-char (point-min))
      (should (eq (get-text-property (point) 'face)
                  'herdr-agents-prompt-metadata))
      (should (string-match-p "C-c C-c" header-line-format))
      (should visual-line-mode)
      (search-forward "── Prompt")
      (should (eq (get-text-property (1- (point)) 'face)
                  'herdr-agents-prompt-input-heading))
      (goto-char (point-min))
      (should-error (insert "bad") :type 'text-read-only)
      (should-error
       (herdr-agents-prompt--validate
        `((result . ((agent . ,(herdr-agents-prompt-test--agent "idle" "/tmp/other"))))))
       :type 'user-error))))

(ert-deftest herdr-agents-prompt-test-branch ()
  (let ((path (make-temp-file "herdr-branch")))
    (unwind-protect
        (progn
          (with-temp-file path
            (insert "{\"type\":\"message\",\"id\":\"a\",\"parentId\":null,\"message\":{\"role\":\"assistant\",\"content\":[{\"type\":\"text\",\"text\":\"Active response\"}]}}\n"
                    "{\"type\":\"message\",\"id\":\"b\",\"parentId\":\"a\",\"message\":{\"role\":\"assistant\",\"content\":\"Other branch\"}}\n"
                    "{\"type\":\"message\",\"id\":\"c\",\"parentId\":\"a\",\"message\":{\"role\":\"user\",\"content\":\"Next request\"}}\n"))
          (should (equal (herdr-agents-prompt--latest path) "Active response")))
      (delete-file path))))

(ert-deftest herdr-agents-prompt-test-failure-retains-draft ()
  (with-temp-buffer
    (herdr-agents-prompt-mode)
    (setq herdr-agents-prompt--pane "p1" herdr-agents-prompt--path "/tmp/session")
    (cl-letf (((symbol-function 'herdr-agents-prompt--latest) (lambda (_) "Response")))
      (herdr-agents-prompt--render (herdr-agents-prompt-test--agent) "Preview"))
    (should-error (herdr-agents-prompt-send) :type 'user-error)
    (insert "Draft")
    (cl-letf (((symbol-function 'herdr-agents--run)
               (lambda (args callback &optional failure)
                 (if (equal (cadr args) "get")
                     (funcall callback
                              `((result . ((agent . ,(herdr-agents-prompt-test--agent))))))
                   (funcall failure "Disconnected")))))
      (herdr-agents-prompt-send)
      (should-not herdr-agents-prompt--busy)
      (should (equal (herdr-agents-prompt--text) "Draft")))
    (setq herdr-agents-prompt--busy t)
    (should-error (herdr-agents-prompt-send) :type 'user-error)))

(provide 'herdr-agents-prompt-test)
;;; herdr-agents-prompt-test.el ends here
