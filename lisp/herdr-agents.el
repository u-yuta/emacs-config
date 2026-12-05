;;; herdr-agents.el --- List agents in Herdr -*- lexical-binding: t; -*-

;;; Commentary:
;; M-x herdr-agents displays the agents in the CLI's default connection.
;; Press g to refresh, RET to focus an agent in Herdr, and q to quit.

;;; Code:

(require 'json)
(require 'subr-x)
(require 'tabulated-list)

(defgroup herdr-agents nil
  "List agents running in Herdr."
  :group 'tools)

(defcustom herdr-agents-preview-width 100
  "Maximum display width of the preview line, including indentation."
  :type '(integer 3)
  :group 'herdr-agents)

(defvar-local herdr-agents--previews nil
  "Preview text indexed by pane ID.")

(defun herdr-agents--normalize-preview (text)
  "Replace a leading skill block in TEXT and normalize whitespace."
  (when (string-match
         "\\`<skill name=\"\\([^\"]+\\)\"[^>]*>\\(?:.\\|\n\\)*?</skill>"
         text)
    (setq text (concat "[skill:" (match-string 1 text) "]"
                       (substring text (match-end 0)))))
  (string-trim (replace-regexp-in-string "[[:space:][:cntrl:]]+" " " text)))

(defun herdr-agents--preview (agent)
  "Read the first user message for AGENT, returning a safe fallback."
  (condition-case nil
      (let* ((session (alist-get 'agent_session agent))
             (path (alist-get 'value session)))
        (if (not (and (equal (alist-get 'agent agent) "pi")
                      (equal (alist-get 'kind session) "path")
                      (stringp path) (file-name-absolute-p path)))
            "(preview unavailable)"
          (with-temp-buffer
            (insert-file-contents path)
            (goto-char (point-min))
            (catch 'preview
              (while (not (eobp))
                (let* ((entry (json-parse-string
                               (buffer-substring-no-properties
                                (line-beginning-position) (line-end-position))
                               :object-type 'alist :array-type 'list
                               :null-object nil :false-object nil))
                       (message (alist-get 'message entry)))
                  (when (and (equal (alist-get 'type entry) "message")
                             (equal (alist-get 'role message) "user"))
                    (let* ((content (alist-get 'content message))
                           (text (if (stringp content) content
                                   (mapconcat
                                    (lambda (block)
                                      (if (equal (alist-get 'type block) "text")
                                          (or (alist-get 'text block) "") ""))
                                    content " "))))
                      (unless (string-empty-p (string-trim text))
                        (throw 'preview
                               (herdr-agents--normalize-preview text))))))
                (forward-line 1))
              "(no messages)"))))
    (error "(preview unavailable)")))

(defun herdr-agents--resize ()
  "Redraw previews to fit the displaying window."
  (when (get-buffer-window (current-buffer) t)
    (tabulated-list-print t)))

(defun herdr-agents--print-entry (id cols)
  "Print ID and COLS followed by a preview with the same entry properties."
  (tabulated-list-print-entry id cols)
  (let* ((inhibit-read-only t)
         (start (point))
         (window (get-buffer-window (current-buffer) t))
         (width (max 0 (min herdr-agents-preview-width
                            (if window (window-body-width window)
                              (frame-width)))))
         (text (concat "  " (or (gethash id herdr-agents--previews)
                                "(preview unavailable)"))))
    (insert (if (> (string-width text) width)
                (let ((suffix (if (>= width (string-width "…")) "…" "")))
                  (concat (truncate-string-to-width
                           text (max 0 (- width (string-width suffix))))
                          suffix))
              text)
            "\n")
    (add-text-properties
     start (point)
     `(tabulated-list-id ,id tabulated-list-entry ,cols face shadow))))

(defvar-local herdr-agents--process nil
  "CLI process currently running for this buffer.")

(defun herdr-agents--run (arguments callback &optional failure)
  "Run Herdr with ARGUMENTS and pass parsed JSON to CALLBACK.
Only one command runs at a time in each buffer.
FAILURE, when non-nil, receives an error message."
  (when (process-live-p herdr-agents--process)
    (user-error "A Herdr command is already running"))
  (unless (executable-find "herdr")
    (user-error "Cannot find herdr in exec-path"))
  (let ((owner (current-buffer))
        (output (generate-new-buffer " *herdr-agents-output*"))
        (errors (generate-new-buffer " *herdr-agents-errors*")))
    (condition-case err
        (setq herdr-agents--process
              (make-process
               :name "herdr-agents" :buffer output :stderr errors
               :command (cons "herdr" arguments) :noquery t
               :sentinel
               (lambda (process _event)
                 (when (memq (process-status process) '(exit signal))
                   (unwind-protect
                       (when (buffer-live-p owner)
                         (with-current-buffer owner
                           (setq herdr-agents--process nil)
                           (condition-case err
                               (if (zerop (process-exit-status process))
                                   (let ((data (with-current-buffer output
                                                 (goto-char (point-min))
                                                 (json-parse-buffer
                                                  :object-type 'alist
                                                  :array-type 'list
                                                  :null-object nil
                                                  :false-object nil))))
                                     (funcall callback data))
                                 (error "%s"
                                        (with-current-buffer errors
                                          (string-trim (buffer-string)))))
                             (error
                              (if failure
                                  (funcall failure (error-message-string err))
                                (message "Herdr: %s (g to refresh)"
                                         (error-message-string err)))))))
                     (kill-buffer output)
                     (kill-buffer errors))))))
      (error
       (kill-buffer output)
       (kill-buffer errors)
       (signal (car err) (cdr err))))))

(defun herdr-agents-refresh ()
  "Refresh the agent list, retaining existing rows if the request fails."
  (interactive)
  (herdr-agents--run
   '("agent" "list")
   (lambda (data)
     (let* ((result (alist-get 'result data))
            (selected (tabulated-list-get-id))
            (previews (make-hash-table :test #'equal))
            (entries
             (progn
               (unless (and (equal (alist-get 'type result) "agent_list")
                            (assq 'agents result))
                 (error "Invalid agent list response"))
               (mapcar
                (lambda (agent)
                  (let ((pane (alist-get 'pane_id agent))
                        (directory (or (alist-get 'foreground_cwd agent)
                                       (alist-get 'cwd agent) "")))
                    (unless (stringp pane)
                      (error "Missing pane ID"))
                    (puthash pane (herdr-agents--preview agent) previews)
                    (list pane
                          (vector (or (alist-get 'agent agent) "")
                                  (or (alist-get 'agent_status agent) "unknown")
                                  pane
                                  (abbreviate-file-name directory)
                                  (or (alist-get 'terminal_title_stripped agent)
                                      "")))))
                (alist-get 'agents result)))))
       (setq tabulated-list-entries entries
             herdr-agents--previews previews)
       (tabulated-list-print t)
       (when selected
         (goto-char (point-min))
         (while (and (not (eobp))
                     (not (equal selected (tabulated-list-get-id))))
           (forward-line 1))
         (when (eobp) (goto-char (point-min))))
       (message "Herdr: %d agents" (length entries))))))

(defun herdr-agents-focus ()
  "Focus the agent at point in Herdr, without raising its OS window."
  (interactive)
  (let ((pane (tabulated-list-get-id)))
    (unless pane (user-error "No agent on this line"))
    (herdr-agents--run
     (list "agent" "focus" pane)
     (lambda (_data) (message "Herdr: focused %s" pane)))))

(autoload 'herdr-agents-compose "herdr-agents-prompt" nil t)

(defvar herdr-agents-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map tabulated-list-mode-map)
    (define-key map (kbd "g") #'herdr-agents-refresh)
    (define-key map (kbd "RET") #'herdr-agents-focus)
    (define-key map (kbd "p") #'herdr-agents-compose)
    map)
  "Keymap for `herdr-agents-mode'.")

(define-derived-mode herdr-agents-mode tabulated-list-mode "Herdr Agents"
  "List running Herdr agents.  Use g to refresh and RET to focus."
  (setq tabulated-list-format
        [("Agent" 12 t) ("Status" 10 t) ("Pane" 10 t)
         ("Directory" 40 t) ("Title" 0 t)])
  (setq tabulated-list-padding 1)
  (setq-local tabulated-list-printer #'herdr-agents--print-entry)
  (add-hook 'window-configuration-change-hook #'herdr-agents--resize nil t)
  (setq herdr-agents--previews (make-hash-table :test #'equal))
  (setq-local revert-buffer-function
              (lambda (&rest _) (herdr-agents-refresh)))
  (tabulated-list-init-header))

;;;###autoload
(defun herdr-agents ()
  "Display agents from the Herdr CLI's default connection."
  (interactive)
  (let ((buffer (get-buffer-create "*Herdr Agents*")))
    (with-current-buffer buffer
      (unless (derived-mode-p 'herdr-agents-mode)
        (herdr-agents-mode)))
    (pop-to-buffer buffer)
    (herdr-agents-refresh)))

(provide 'herdr-agents)
;;; herdr-agents.el ends here
