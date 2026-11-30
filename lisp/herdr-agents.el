;;; herdr-agents.el --- List agents in Herdr -*- lexical-binding: t; -*-

;;; Commentary:
;; M-x herdr-agents displays the agents in the CLI's default connection.
;; Press g to refresh, RET to focus an agent in Herdr, and q to quit.

;;; Code:

(require 'json)
(require 'subr-x)
(require 'tabulated-list)

(defvar-local herdr-agents--process nil
  "CLI process currently running for this buffer.")

(defun herdr-agents--run (arguments callback)
  "Run Herdr with ARGUMENTS and pass parsed JSON to CALLBACK.
Only one command runs at a time in each list buffer."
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
                              (message "Herdr: %s (g to refresh)"
                                       (error-message-string err))))))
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
                    (list pane
                          (vector (or (alist-get 'agent agent) "")
                                  (or (alist-get 'agent_status agent) "unknown")
                                  pane
                                  (abbreviate-file-name directory)
                                  (or (alist-get 'terminal_title_stripped agent)
                                      "")))))
                (alist-get 'agents result)))))
       (setq tabulated-list-entries entries)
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

(defvar herdr-agents-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map tabulated-list-mode-map)
    (define-key map (kbd "g") #'herdr-agents-refresh)
    (define-key map (kbd "RET") #'herdr-agents-focus)
    map)
  "Keymap for `herdr-agents-mode'.")

(define-derived-mode herdr-agents-mode tabulated-list-mode "Herdr Agents"
  "List running Herdr agents.  Use g to refresh and RET to focus."
  (setq tabulated-list-format
        [("Agent" 12 t) ("Status" 10 t) ("Pane" 10 t)
         ("Directory" 40 t) ("Title" 0 t)])
  (setq tabulated-list-padding 1)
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
