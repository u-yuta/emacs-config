;;; herdr-agents-prompt-test.el --- Prompt editor tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'herdr-agents-prompt)

(defun herdr-agents-prompt-test--agent (path &optional status)
  "Build a Pi agent referring to PATH with STATUS."
  `((pane_id . "p1") (agent . "pi") (agent_status . ,(or status "idle"))
    (agent_session . ((kind . "path") (value . ,path)))))

(defmacro herdr-agents-prompt-test-with-editor (&rest body)
  "Run BODY with an editor and a queued CLI adapter.
BODY can use `editor', `origin', `path', `agent', `requests' and `displayed'."
  (declare (indent 0) (debug t))
  `(let* ((path (make-temp-file "herdr-prompt-session"))
          (agent (herdr-agents-prompt-test--agent path))
          (origin (generate-new-buffer " *herdr-list-test*"))
          (editor (generate-new-buffer " *herdr-prompt-test*"))
          requests displayed)
     (unwind-protect
         (progn
           (with-temp-file path
             (insert (json-serialize
                      '((type . "message") (id . "a")
                        (message . ((role . "assistant")
                                    (content . "Previous response")))))
                     "\n"))
           (with-current-buffer editor
             (herdr-agents-prompt-mode)
             (setq herdr-agents-prompt--pane "p1"
                   herdr-agents-prompt--path path
                   herdr-agents-prompt--origin origin)
             (herdr-agents-prompt--render agent "Session preview text")
             (cl-letf (((symbol-function 'herdr-agents--run)
                        (lambda (args success &optional failure)
                          (setq requests
                                (append requests
                                        (list (list args success failure
                                                    (current-buffer)))))))
                       ((symbol-function 'pop-to-buffer)
                        (lambda (buffer &rest _args) (setq displayed buffer))))
               ,@body)))
       (dolist (buffer (list editor origin))
         (when (buffer-live-p buffer)
           (with-current-buffer buffer (set-buffer-modified-p nil))
           (kill-buffer buffer)))
       (delete-file path))))

(defun herdr-agents-prompt-test--reply (request &optional agent failure)
  "Complete REQUEST with AGENT, or report FAILURE."
  (with-current-buffer (nth 3 request)
    (if failure
        (funcall (nth 2 request) failure)
      (funcall (nth 1 request) `((result . ((agent . ,agent))))))))

(ert-deftest herdr-agents-prompt-test-send ()
  (dolist (status '("idle" "done" "working" "blocked" "unknown"))
    (herdr-agents-prompt-test-with-editor
      (insert "Request\nwith $special characters")
      (herdr-agents-prompt-send)
      (should (equal (caar requests) '("agent" "get" "p1")))
      (herdr-agents-prompt-test--reply
       (pop requests) (herdr-agents-prompt-test--agent path status))
      (if (member status '("idle" "done"))
          (progn
            (should (equal (caar requests)
                           '("agent" "prompt" "p1" "Request\nwith $special characters")))
            (herdr-agents-prompt-test--reply (pop requests))
            (should-not (buffer-live-p editor))
            (should (eq displayed origin)))
        (should-not requests)
        (should (equal (herdr-agents-prompt--text)
                       "Request\nwith $special characters"))
        ;; Rejection must leave the editor usable.
        (herdr-agents-prompt-send)
        (should (= (length requests) 1))))))

(ert-deftest herdr-agents-prompt-test-changed-session ()
  (herdr-agents-prompt-test-with-editor
    (insert "Draft")
    (herdr-agents-prompt-send)
    (herdr-agents-prompt-test--reply
     (pop requests) (herdr-agents-prompt-test--agent "/tmp/different-session"))
    (should-not requests)
    (should (equal (herdr-agents-prompt--text) "Draft"))
    (herdr-agents-prompt-send)
    (should (= (length requests) 1))))

(ert-deftest herdr-agents-prompt-test-empty-and-duplicate ()
  (herdr-agents-prompt-test-with-editor
    (insert " \n\t")
    (should-error (herdr-agents-prompt-send) :type 'user-error)
    (should-not requests)
    (insert "Draft")
    (herdr-agents-prompt-send)
    (should-error (herdr-agents-prompt-send) :type 'user-error)
    (herdr-agents-prompt-test--reply (pop requests) agent)
    (should-error (herdr-agents-prompt-send) :type 'user-error)
    (should (= (length requests) 1))))

(ert-deftest herdr-agents-prompt-test-failure-retains-draft ()
  (dolist (stage '(check submit))
    (herdr-agents-prompt-test-with-editor
      (insert "Draft")
      (herdr-agents-prompt-send)
      (when (eq stage 'submit)
        (herdr-agents-prompt-test--reply (pop requests) agent))
      (herdr-agents-prompt-test--reply (pop requests) nil "Disconnected")
      (should-not requests)
      (should (equal (herdr-agents-prompt--text) "Draft"))
      (herdr-agents-prompt-send)
      (should (= (length requests) 1)))))

(ert-deftest herdr-agents-prompt-test-edits-during-send ()
  (herdr-agents-prompt-test-with-editor
    (insert "Original")
    (herdr-agents-prompt-send)
    (herdr-agents-prompt-test--reply (pop requests) agent)
    (insert " plus new edits")
    (should (equal (car (last (caar requests))) "Original"))
    (herdr-agents-prompt-test--reply (pop requests))
    (should (buffer-live-p editor))
    (should (equal (herdr-agents-prompt--text) "Original plus new edits"))
    (should-not displayed)
    (herdr-agents-prompt-send)
    (should (= (length requests) 1))))

(ert-deftest herdr-agents-prompt-test-refresh-context ()
  (herdr-agents-prompt-test-with-editor
    (insert "Draft")
    (with-temp-file path
      (insert (json-serialize
               '((type . "message") (id . "b")
                 (message . ((role . "assistant") (content . "Updated response")))))
              "\n"))
    (herdr-agents-prompt-refresh)
    (herdr-agents-prompt-test--reply (pop requests) agent)
    (should (equal (herdr-agents-prompt--text) "Draft"))
    (should (string-match-p "Updated response" (buffer-string)))
    (goto-char (point-min))
    (should-error (insert "bad") :type 'text-read-only)))

(ert-deftest herdr-agents-prompt-test-style-and-key-guide ()
  (herdr-agents-prompt-test-with-editor
    (should visual-line-mode)
    (goto-char (point-min))
    (should (eq (get-text-property (point) 'face)
                'herdr-agents-prompt-metadata))
    (search-forward "Session preview text")
    (should (eq (get-text-property (1- (point)) 'face)
                'herdr-agents-prompt-preview))
    (search-forward "── Prompt")
    (should (eq (get-text-property (1- (point)) 'face)
                'herdr-agents-prompt-input-heading))
    (should (string-match-p "C-c C-c: Send" (eval (cadr header-line-format) t)))
    (use-local-map (copy-keymap (current-local-map)))
    (local-unset-key (kbd "C-c C-c"))
    (local-set-key (kbd "C-c s") #'herdr-agents-prompt-send)
    (should (string-match-p "C-c s: Send" (eval (cadr header-line-format) t)))))

(ert-deftest herdr-agents-prompt-test-cancel ()
  (herdr-agents-prompt-test-with-editor
    (insert "Draft")
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
      (herdr-agents-prompt-cancel))
    (should (equal (herdr-agents-prompt--text) "Draft"))
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
      (herdr-agents-prompt-cancel))
    (should-not (buffer-live-p editor))
    (should (eq displayed origin))))

(ert-deftest herdr-agents-prompt-test-compose-and-reuse ()
  (dolist (reuse '(nil t))
    (herdr-agents-prompt-test-with-editor
      (if reuse (insert "Existing draft")
        (set-buffer-modified-p nil)
        (kill-buffer editor))
      (with-current-buffer origin
        (herdr-agents-mode)
        (puthash "p1" "List preview" herdr-agents--previews)
        (setq tabulated-list-entries '(("p1" ["pi" "idle" "p1" "" ""])))
        (tabulated-list-print)
        (goto-char (point-min))
        (while (not (tabulated-list-get-id)) (forward-line 1))
        (forward-line 1)
        (herdr-agents-compose))
      (herdr-agents-prompt-test--reply (pop requests) agent)
      (if reuse
          (should (eq displayed editor))
        (setq editor displayed))
      (should (buffer-live-p editor))
      (with-current-buffer editor
        (should (equal (herdr-agents-prompt--text) (if reuse "Existing draft" "")))
        (should (string-match-p "Previous response" (buffer-string)))
        (unless reuse
          (should (string-match-p "List preview" (buffer-string))))))))

(provide 'herdr-agents-prompt-test)
;;; herdr-agents-prompt-test.el ends here
