;;; herdr-agents-test.el --- Preview tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'herdr-agents)

(ert-deftest herdr-agents-test-normalize ()
  (should (equal (herdr-agents--normalize-preview
                  "<skill name=\"debug\" location=\"/tmp/SKILL.md\">\nbody\n</skill>\n\nInvestigate\tthe cause")
                 "[skill:debug] Investigate the cause"))
  (should (equal (herdr-agents--normalize-preview
                  "<skill name=\"debug\">body</skill>")
                 "[skill:debug]"))
  (should (equal (herdr-agents--normalize-preview " a\n b ") "a b"))
  (should (equal (herdr-agents--normalize-preview "<skill broken> abc")
                 "<skill broken> abc")))

(ert-deftest herdr-agents-test-read-preview ()
  (let* ((file (make-temp-file "herdr-preview"))
         (agent `((agent . "pi")
                  (agent_session . ((kind . "path") (value . ,file))))))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "{\"type\":\"session\"}\n"
                    "{\"type\":\"message\",\"message\":{\"role\":\"assistant\",\"content\":[]}}\n"
                    "{\"type\":\"message\",\"message\":{\"role\":\"user\",\"content\":[{\"type\":\"image\"}]}}\n"
                    "{\"type\":\"message\",\"message\":{\"role\":\"user\",\"content\":[{\"type\":\"text\",\"text\":\"First request\"}]}}\n"))
          (should (equal (herdr-agents--preview agent) "First request"))
          (with-temp-file file (insert "{\"type\":\"session\"}\n"))
          (should (equal (herdr-agents--preview agent) "(no messages)"))
          (with-temp-file file (insert "invalid\n"))
          (should (equal (herdr-agents--preview agent) "(preview unavailable)")))
      (delete-file file))
    (should (equal (herdr-agents--preview agent) "(preview unavailable)"))
    (should (equal (herdr-agents--preview '((agent . "other")))
                   "(preview unavailable)"))))

(ert-deftest herdr-agents-test-two-line-entries ()
  (with-temp-buffer
    (herdr-agents-mode)
    (let ((herdr-agents-preview-width 12))
      (puthash "p1" "A long session preview" herdr-agents--previews)
      (setq tabulated-list-entries
            '(("p1" ["pi" "idle" "p1" "/tmp" "title"])
              ("p2" ["pi" "working" "p2" "/tmp" "title"])))
      (tabulated-list-print)
      (goto-char (point-min))
      (should (equal (tabulated-list-get-id) "p1"))
      (forward-line 1)
      (should (equal (tabulated-list-get-id) "p1"))
      (should (<= (string-width (buffer-substring-no-properties
                                (line-beginning-position) (line-end-position)))
                  12))
      (cl-letf (((symbol-function 'herdr-agents--run)
                 (lambda (args _callback)
                   (should (equal args '("agent" "focus" "p1"))))))
        (herdr-agents-focus))
      (forward-line 1)
      (should (equal (tabulated-list-get-id) "p2"))
      (should (= (count-lines (point-min) (point-max)) 4)))))

(provide 'herdr-agents-test)
;;; herdr-agents-test.el ends here
