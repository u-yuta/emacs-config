;;; herdr-agents-tests.el --- Tests for Herdr list -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'herdr-agents)

(ert-deftest herdr-agents-refresh-and-selection ()
  (with-temp-buffer
    (herdr-agents-mode)
    (let ((data '((result (type . "agent_list")
                         (agents . (((pane_id . "w1:p1") (agent . "pi")
                                     (agent_status . "idle") (cwd . "/tmp"))
                                    ((pane_id . "w1:p2") (agent . "codex")
                                     (foreground_cwd . "/var"))))))))
      (cl-letf (((symbol-function 'herdr-agents--run)
                 (lambda (_args callback) (funcall callback data))))
        (herdr-agents-refresh)
        (should (= 2 (length tabulated-list-entries)))
        (goto-char (point-min))
        (forward-line 1)
        (should (equal "w1:p2" (tabulated-list-get-id)))
        (herdr-agents-refresh)
        (should (equal "w1:p2" (tabulated-list-get-id)))
        (setq data '((result (type . "agent_list") (agents))))
        (herdr-agents-refresh)
        (should-not tabulated-list-entries)))))

(ert-deftest herdr-agents-invalid-response-retains-rows ()
  (with-temp-buffer
    (herdr-agents-mode)
    (setq tabulated-list-entries '(("old" ["pi" "idle" "old" "" ""])))
    (cl-letf (((symbol-function 'herdr-agents--run)
               (lambda (_args callback) (funcall callback nil))))
      (should-error (herdr-agents-refresh))
      (should (equal "old" (caar tabulated-list-entries))))))

(ert-deftest herdr-agents-focus-target-and-keymap ()
  (with-temp-buffer
    (herdr-agents-mode)
    (should (eq (key-binding (kbd "g")) #'herdr-agents-refresh))
    (should (eq (key-binding (kbd "RET")) #'herdr-agents-focus))
    (should (eq (key-binding (kbd "q")) #'quit-window))
    (should-error (herdr-agents-focus) :type 'user-error)
    (setq tabulated-list-entries '(("w1:p2" ["pi" "idle" "w1:p2" "" ""])))
    (tabulated-list-print)
    (goto-char (point-min))
    (cl-letf (((symbol-function 'herdr-agents--run)
               (lambda (args callback)
                 (should (equal args '("agent" "focus" "w1:p2")))
                 (funcall callback nil))))
      (herdr-agents-focus))))

(provide 'herdr-agents-tests)
;;; herdr-agents-tests.el ends here
