;;; herdr-agents-session-test.el --- Pi context tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'herdr-agents-session)

(defun herdr-agents-session-test--message (id role content &optional parent)
  "Build a message entry with ID, ROLE, CONTENT and PARENT."
  `((type . "message") (id . ,id) (parentId . ,parent)
    (message . ((role . ,role) (content . ,content)))))

(defmacro herdr-agents-session-test-with-file (entries &rest body)
  "Write ENTRIES as JSONL and run BODY with `path' and `agent'."
  (declare (indent 1) (debug t))
  `(let* ((path (make-temp-file "herdr-session-test"))
          (agent `((agent . "pi")
                   (agent_session . ((kind . "path") (value . ,path))))))
     (unwind-protect
         (progn
           (with-temp-file path
             (dolist (entry ,entries) (insert (json-serialize entry) "\n")))
           ,@body)
       (delete-file path))))

(ert-deftest herdr-agents-session-test-preview-normalization ()
  (dolist (example
           '(("<skill name=\"debug\" location=\"/tmp/SKILL.md\">\nbody\n</skill>\n\nInvestigate\tthe cause"
              . "[skill:debug] Investigate the cause")
             ("<skill name=\"debug\">body</skill>" . "[skill:debug]")
             (" a\n b " . "a b")
             ("<skill broken> abc" . "<skill broken> abc")))
    (herdr-agents-session-test-with-file
        (list (herdr-agents-session-test--message "a" "user" (car example)))
      (should (equal (herdr-agents-session-preview agent) (cdr example))))))

(ert-deftest herdr-agents-session-test-blocks-and-empty-messages ()
  (herdr-agents-session-test-with-file
      (list
       (herdr-agents-session-test--message "a" "user" [((type . "image"))])
       (herdr-agents-session-test--message "b" "user" " \n " "a")
       (herdr-agents-session-test--message
        "c" "user"
        [((type . "text") (text . "First"))
         ((type . "image"))
         ((type . "text") (text . "request"))] "b")
       (herdr-agents-session-test--message
        "d" "assistant"
        [((type . "thinking") (thinking . "Private"))
         ((type . "text") (text . "First paragraph"))
         ((type . "toolCall") (name . "read"))
         ((type . "text") (text . "Second paragraph"))] "c")
       (herdr-agents-session-test--message
        "e" "assistant" [((type . "toolCall") (name . "read"))] "d")
       (herdr-agents-session-test--message "f" "toolResult" "Tool output" "e"))
    (should (equal (herdr-agents-session-preview agent) "First request"))
    (should (equal (herdr-agents-session-latest path)
                   "First paragraph\nSecond paragraph"))))

(ert-deftest herdr-agents-session-test-branch ()
  (herdr-agents-session-test-with-file
      (list
       (herdr-agents-session-test--message "u" "user" "Original request")
       (herdr-agents-session-test--message "a" "assistant" "Active response" "u")
       (herdr-agents-session-test--message "b" "assistant" "Other branch" "a")
       (herdr-agents-session-test--message "c" "user" "Next request" "a"))
    (should (equal (herdr-agents-session-preview agent) "Original request"))
    (should (equal (herdr-agents-session-latest path) "Active response"))))

(ert-deftest herdr-agents-session-test-fallbacks ()
  (herdr-agents-session-test-with-file nil
    (should (equal (herdr-agents-session-preview agent) "(no messages)"))
    (should (equal (herdr-agents-session-latest path) "(no response)"))
    (with-temp-file path (insert "invalid\n"))
    (should (equal (herdr-agents-session-preview agent) "(preview unavailable)"))
    (should (equal (herdr-agents-session-latest path) "(response unavailable)")))
  (should (equal (herdr-agents-session-preview '((agent . "other")))
                 "(preview unavailable)"))
  (herdr-agents-session-test-with-file nil
    (delete-file path)
    (should (equal (herdr-agents-session-preview agent) "(preview unavailable)"))
    (should (equal (herdr-agents-session-latest path) "(response unavailable)"))))

(ert-deftest herdr-agents-session-test-preview-stops-at-first-message ()
  (herdr-agents-session-test-with-file
      (list (herdr-agents-session-test--message "a" "user" "First request"))
    (write-region "incomplete" nil path t 'silent)
    ;; Preview never needed the rest of the file; latest still requires valid JSONL.
    (should (equal (herdr-agents-session-preview agent) "First request"))
    (should (equal (herdr-agents-session-latest path) "(response unavailable)"))))

(ert-deftest herdr-agents-session-test-path ()
  (dolist (agent '(((agent . "pi") (agent_session . ((kind . "id") (value . "id"))))
                   ((agent . "pi") (agent_session . ((kind . "path") (value . "relative"))))
                   ((agent . "other") (agent_session . ((kind . "path") (value . "/tmp/session"))))))
    (should-not (herdr-agents-session-path agent)))
  (herdr-agents-session-test-with-file nil
    (should (equal (herdr-agents-session-path agent) path))))

(ert-deftest herdr-agents-session-test-broken-parent-links ()
  (dolist (entries
           (list (list (herdr-agents-session-test--message "a" "user" "Request" "missing"))
                 (list (herdr-agents-session-test--message "a" "user" "Request" "b")
                       (herdr-agents-session-test--message "b" "user" "Again" "a"))))
    (herdr-agents-session-test-with-file entries
      (should (equal (herdr-agents-session-latest path) "(no response)")))))

(provide 'herdr-agents-session-test)
;;; herdr-agents-session-test.el ends here
