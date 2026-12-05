;;; herdr-agents-prompt.el --- Compose Herdr prompts -*- lexical-binding: t; -*-

;;; Commentary:
;; Compose prompts with read-only session context.  No automatic retries.

;;; Code:

(require 'herdr-agents)
(require 'cl-lib)

(defface herdr-agents-prompt-heading
  '((t (:inherit font-lock-keyword-face :weight bold :extend t)))
  "Face for context section headings."
  :group 'herdr-agents)

(defface herdr-agents-prompt-metadata
  '((t (:inherit shadow :height 0.9)))
  "Face for destination metadata."
  :group 'herdr-agents)

(defface herdr-agents-prompt-preview
  '((t (:inherit shadow)))
  "Face for session previews at the normal font size."
  :group 'herdr-agents)

(defface herdr-agents-prompt-input-heading
  '((t (:inherit font-lock-keyword-face :weight bold :extend t)))
  "Face marking the beginning of the editable prompt."
  :group 'herdr-agents)

(defun herdr-agents-prompt--response-display (text)
  "Return TEXT with Markdown highlighting when available."
  (if (not (require 'markdown-mode nil t)) text
    (with-temp-buffer
      (insert text)
      (delay-mode-hooks (markdown-mode))
      (font-lock-ensure)
      (buffer-string))))

(defvar-local herdr-agents-prompt--pane nil)
(defvar-local herdr-agents-prompt--path nil)
(defvar-local herdr-agents-prompt--origin nil)
(defvar-local herdr-agents-prompt--start nil)
(defvar-local herdr-agents-prompt--busy nil)

(defun herdr-agents-prompt--session-path (agent)
  "Return the absolute Pi session path in AGENT, or nil."
  (let* ((session (alist-get 'agent_session agent))
         (path (alist-get 'value session)))
    (and (equal (alist-get 'agent agent) "pi")
         (equal (alist-get 'kind session) "path")
         (stringp path) (file-name-absolute-p path) path)))

(defun herdr-agents-prompt--latest (path)
  "Read the latest assistant text on the active branch in PATH."
  (condition-case nil
      (with-temp-buffer
        (insert-file-contents path)
        (let ((entries (make-hash-table :test #'equal)) leaf)
          (goto-char (point-min))
          (while (not (eobp))
            (let* ((entry (json-parse-string
                           (buffer-substring-no-properties
                            (line-beginning-position) (line-end-position))
                           :object-type 'alist :array-type 'list
                           :null-object nil :false-object nil))
                   (id (alist-get 'id entry)))
              (when id
                (puthash id entry entries)
                (setq leaf id)))
            (forward-line 1))
          (catch 'response
            (let ((visited (make-hash-table :test #'equal)))
              (while (and leaf (not (gethash leaf visited)))
                (puthash leaf t visited)
                (let* ((entry (gethash leaf entries))
                       (message (alist-get 'message entry)))
                  (when (and (equal (alist-get 'type entry) "message")
                             (equal (alist-get 'role message) "assistant"))
                    (let* ((content (alist-get 'content message))
                           (text (if (stringp content) content
                                   (mapconcat
                                    (lambda (block) (alist-get 'text block))
                                    (cl-remove-if-not
                                     (lambda (block)
                                       (equal (alist-get 'type block) "text"))
                                     content) "\n"))))
                      (unless (string-empty-p (string-trim text))
                        (throw 'response text))))
                  (setq leaf (alist-get 'parentId entry)))))
            "(no response)")))
    (error "(response unavailable)")))

(defun herdr-agents-prompt--text ()
  "Return only the editable prompt."
  (buffer-substring-no-properties herdr-agents-prompt--start (point-max)))

(defun herdr-agents-prompt--render (agent preview)
  "Update read-only context for AGENT with PREVIEW, preserving the draft."
  (let ((text (if herdr-agents-prompt--start
                  (herdr-agents-prompt--text) ""))
        (inhibit-read-only t))
    (erase-buffer)
    (insert (propertize
             (format "Agent: pi   Pane: %s   Directory: %s\n\n"
                     herdr-agents-prompt--pane
                     (or (alist-get 'foreground_cwd agent)
                         (alist-get 'cwd agent) ""))
             'face 'herdr-agents-prompt-metadata)
            (propertize "Session preview\n" 'face 'herdr-agents-prompt-heading)
            (propertize preview 'face 'herdr-agents-prompt-preview)
            "\n\n"
            (propertize "Latest response\n" 'face 'herdr-agents-prompt-heading)
            (herdr-agents-prompt--response-display
             (herdr-agents-prompt--latest herdr-agents-prompt--path))
            "\n\n"
            (propertize "── Prompt ──────────────────────────────────\n"
                        'face 'herdr-agents-prompt-input-heading))
    (add-text-properties (point-min) (point)
                         '(read-only t front-sticky (read-only) rear-nonsticky t))
    (setq herdr-agents-prompt--start (copy-marker (point)))
    (insert text)
    (set-buffer-modified-p (not (string-empty-p text)))))

(defun herdr-agents-prompt--validate (data)
  "Validate DATA against the original session and return its agent."
  (let ((agent (alist-get 'agent (alist-get 'result data))))
    (unless (and (equal (alist-get 'pane_id agent) herdr-agents-prompt--pane)
                 (equal (herdr-agents-prompt--session-path agent)
                        herdr-agents-prompt--path))
      (user-error "Session changed or unavailable; reopen the editor (draft retained)"))
    agent))

(defun herdr-agents-prompt-refresh ()
  "Refresh session context without replacing the draft or target."
  (interactive)
  (when herdr-agents-prompt--busy (user-error "Submission in progress"))
  (herdr-agents--run
   (list "agent" "get" herdr-agents-prompt--pane)
   (lambda (data)
     (let ((agent (herdr-agents-prompt--validate data)))
       (herdr-agents-prompt--render agent (herdr-agents--preview agent))))))

(defun herdr-agents-prompt-send ()
  "Validate the current target and submit the draft once."
  (interactive)
  (when (or herdr-agents-prompt--busy (process-live-p herdr-agents--process))
    (user-error "A Herdr command is already running"))
  (let ((text (herdr-agents-prompt--text)))
    (when (string-empty-p (string-trim text)) (user-error "Prompt is empty"))
    (setq herdr-agents-prompt--busy t)
    (let ((fail (lambda (reason)
                  (setq herdr-agents-prompt--busy nil)
                  (message "Herdr: %s (draft retained)" reason))))
      (condition-case err
          (herdr-agents--run
           (list "agent" "get" herdr-agents-prompt--pane)
           (lambda (data)
             (condition-case err
                 (let ((agent (herdr-agents-prompt--validate data)))
                   (unless (member (alist-get 'agent_status agent) '("idle" "done"))
                     (user-error "Agent is %s; send only when idle/done (use Herdr for blocked agents)"
                                 (alist-get 'agent_status agent)))
                   (herdr-agents--run
                    (list "agent" "prompt" herdr-agents-prompt--pane text)
                    (lambda (_data)
                      (setq herdr-agents-prompt--busy nil)
                      ;; Preserve any edits made while the request was in flight.
                      (if (not (equal text (herdr-agents-prompt--text)))
                          (message "Herdr: sent; newer edits retained")
                        (let ((origin herdr-agents-prompt--origin))
                          (set-buffer-modified-p nil)
                          (kill-buffer (current-buffer))
                          (when (buffer-live-p origin) (pop-to-buffer origin))
                          (message "Herdr: prompt sent"))))
                    (lambda (reason)
                      (funcall fail
                               (concat reason "; delivery may have occurred; check Herdr before retrying")))))
               (error (funcall fail (error-message-string err)))))
           fail)
        (error (funcall fail (error-message-string err)))))))

(defun herdr-agents-prompt-cancel ()
  "Discard the draft after confirmation."
  (interactive)
  (when (or herdr-agents-prompt--busy (process-live-p herdr-agents--process))
    (user-error "A Herdr command is still running"))
  (when (or (string-empty-p (herdr-agents-prompt--text))
            (yes-or-no-p "Discard this prompt? "))
    (let ((origin herdr-agents-prompt--origin))
      (set-buffer-modified-p nil)
      (kill-buffer (current-buffer))
      (when (buffer-live-p origin) (pop-to-buffer origin)))))

(defvar herdr-agents-prompt-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'herdr-agents-prompt-send)
    (define-key map (kbd "C-c C-k") #'herdr-agents-prompt-cancel)
    (define-key map (kbd "C-c C-g") #'herdr-agents-prompt-refresh)
    map))

(define-derived-mode herdr-agents-prompt-mode text-mode "Herdr Prompt"
  "Edit a prompt.  C-c C-c sends, C-c C-k cancels, C-c C-g updates context."
  (setq-local header-line-format
              " C-c C-c: Send   C-c C-g: Refresh context   C-c C-k: Cancel")
  (setq-local line-spacing 0.15)
  (setq-local word-wrap t)
  (visual-line-mode 1))

;;;###autoload
(defun herdr-agents-compose ()
  "Open a prompt editor for the agent at point."
  (interactive)
  (let ((pane (tabulated-list-get-id))
        (origin (current-buffer))
        (previews herdr-agents--previews))
    (unless pane (user-error "No agent on this line"))
    (herdr-agents--run
     (list "agent" "get" pane)
     (lambda (data)
       (let* ((agent (alist-get 'agent (alist-get 'result data)))
              (path (herdr-agents-prompt--session-path agent)))
         (unless (and path (equal pane (alist-get 'pane_id agent)))
           (user-error "A Pi session path is required"))
         (let ((buffer
                (cl-find-if
                 (lambda (buffer)
                   (with-current-buffer buffer
                     (and (derived-mode-p 'herdr-agents-prompt-mode)
                          (equal herdr-agents-prompt--pane pane)
                          (equal herdr-agents-prompt--path path))))
                 (buffer-list))))
           (unless buffer
             (setq buffer (generate-new-buffer (format "*Herdr Prompt %s*" pane)))
             (with-current-buffer buffer
               (herdr-agents-prompt-mode)
               (setq herdr-agents-prompt--pane pane
                     herdr-agents-prompt--path path
                     herdr-agents-prompt--origin origin)
               (herdr-agents-prompt--render
                agent (or (and previews (gethash pane previews))
                          (herdr-agents--preview agent)))))
           (pop-to-buffer buffer)
           (goto-char (point-max))))))))

(provide 'herdr-agents-prompt)
;;; herdr-agents-prompt.el ends here
