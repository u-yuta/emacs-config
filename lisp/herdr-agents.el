;;; herdr-agents.el --- List agents in Herdr -*- lexical-binding: t; -*-

;;; Commentary:
;; M-x herdr-agents displays the agents in the CLI's default connection.
;; Press g to refresh, RET to focus, p to compose a prompt, and q to quit.

;;; Code:

(require 'json)
(require 'subr-x)
(require 'tabulated-list)
(require 'herdr-agents-session)

(defgroup herdr-agents nil
  "List agents running in Herdr."
  :group 'tools)

(defcustom herdr-agents-preview-width 100
  "Maximum display width of the preview line, including indentation."
  :type '(integer 3)
  :group 'herdr-agents)

(defvar-local herdr-agents--previews nil
  "Preview text indexed by pane ID.")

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
  "CLI process awaiting completion handling in this buffer.
Keep it until its sentinel runs, even if the process has already exited.")

(defun herdr-agents--run (arguments callback &optional failure)
  "Run Herdr with ARGUMENTS in the current buffer.
Call CALLBACK with parsed JSON, or FAILURE with a command error message.
Startup and asynchronous failures follow the same path.  Errors raised by
CALLBACK are reported separately: they do not mean the command failed.
Only one command runs at a time in each buffer."
  (when herdr-agents--process
    (user-error "A Herdr command is already running"))
  (let ((owner (current-buffer))
        (output (generate-new-buffer " *herdr-agents-output*"))
        (errors (generate-new-buffer " *herdr-agents-errors*"))
        (failure (or failure (lambda (reason) (message "Herdr: %s" reason)))))
    (condition-case err
        (setq herdr-agents--process
              (make-process
               :name "herdr-agents" :buffer output :stderr errors
               :command (cons "herdr" arguments) :noquery t
               :sentinel
               (lambda (process _event)
                 (when (memq (process-status process) '(exit signal))
                   (unwind-protect
                       (when (and (buffer-live-p owner)
                                  (eq process (buffer-local-value
                                               'herdr-agents--process owner)))
                         (with-current-buffer owner
                           (setq herdr-agents--process nil)
                           (let (data reason)
                             (condition-case err
                                 (if (zerop (process-exit-status process))
                                     (setq data
                                           (with-current-buffer output
                                             (goto-char (point-min))
                                             (json-parse-buffer
                                              :object-type 'alist :array-type 'list
                                              :null-object nil :false-object nil)))
                                   (error "%s"
                                          (with-current-buffer errors
                                            (string-trim (buffer-string)))))
                               (error (setq reason (error-message-string err))))
                             (if reason
                                 (funcall failure reason)
                               (condition-case err
                                   (funcall callback data)
                                 (error
                                  (message "Herdr: command succeeded; result handling failed: %s"
                                           (error-message-string err))))))))
                     (kill-buffer output)
                     (kill-buffer errors))))))
      (error
       (kill-buffer output)
       (kill-buffer errors)
       (funcall failure (error-message-string err))))))

(defun herdr-agents-refresh ()
  "Refresh the agent list, retaining existing rows if the request fails."
  (interactive)
  (herdr-agents--run
   '("agent" "list")
   (lambda (data)
     (let* ((result (alist-get 'result data))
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
                    (puthash pane (herdr-agents-session-preview agent) previews)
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
       (when (and entries (not (tabulated-list-get-id)))
         (goto-char (point-min))
         (forward-line 1))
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
  (setq-local tabulated-list-use-header-line nil)
  (tabulated-list-init-header)
  (setq-local header-line-format
              '(:eval
                (substitute-command-keys
                 " \\[herdr-agents-focus]: Focus   \\[herdr-agents-compose]: Compose prompt   \\[herdr-agents-refresh]: Refresh   \\[quit-window]: Quit"))))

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
