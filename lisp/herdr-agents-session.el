;;; herdr-agents-session.el --- Read Pi session context -*- lexical-binding: t; -*-

;;; Commentary:
;; The preview uses the first user message in the file.  The latest response
;; follows the active branch, walking parentId links from the last entry.

;;; Code:

(require 'json)
(require 'subr-x)
(require 'cl-lib)

(defun herdr-agents-session-path (agent)
  "Return the absolute Pi session path in AGENT, or nil."
  (let* ((session (alist-get 'agent_session agent))
         (path (alist-get 'value session)))
    (and (equal (alist-get 'agent agent) "pi")
         (equal (alist-get 'kind session) "path")
         (stringp path) (file-name-absolute-p path) path)))

(defun herdr-agents-session--read-until (path function)
  "Read entries in PATH until FUNCTION returns non-nil, then return it.
Signal read and parse errors.  Return nil at the end of the file."
  (with-temp-buffer
    (insert-file-contents path)
    (goto-char (point-min))
    (catch 'found
      (while (not (eobp))
        (let* ((entry (json-parse-string
                       (buffer-substring-no-properties
                        (line-beginning-position) (line-end-position))
                       :object-type 'alist :array-type 'list
                       :null-object nil :false-object nil))
               (result (funcall function entry)))
          (when result (throw 'found result)))
        (forward-line 1)))))

(defun herdr-agents-session--text (entry role separator)
  "Extract text from a message ENTRY with ROLE, joining blocks by SEPARATOR."
  (let ((message (alist-get 'message entry)))
    (when (and (equal (alist-get 'type entry) "message")
               (equal (alist-get 'role message) role))
      (let* ((content (alist-get 'content message))
             (text (if (stringp content) content
                     (mapconcat
                      (lambda (block) (alist-get 'text block))
                      (cl-remove-if-not
                       (lambda (block) (equal (alist-get 'type block) "text"))
                       content)
                      separator))))
        (unless (string-empty-p (string-trim text)) text)))))

(defun herdr-agents-session--normalize-preview (text)
  "Replace a leading skill block in TEXT and normalize whitespace."
  (when (string-match
         "\\`<skill name=\"\\([^\"]+\\)\"[^>]*>\\(?:.\\|\n\\)*?</skill>"
         text)
    (setq text (concat "[skill:" (match-string 1 text) "]"
                       (substring text (match-end 0)))))
  (string-trim (replace-regexp-in-string "[[:space:][:cntrl:]]+" " " text)))

(defun herdr-agents-session-preview (agent)
  "Return AGENT's first user message as a one-line preview.
Return a displayable fallback when no message or readable Pi session exists."
  (condition-case nil
      (let ((path (herdr-agents-session-path agent)))
        (if (not path) "(preview unavailable)"
          (or (herdr-agents-session--read-until
               path
               (lambda (entry)
                 (let ((text (herdr-agents-session--text entry "user" " ")))
                   (when text (herdr-agents-session--normalize-preview text)))))
              "(no messages)")))
    (error "(preview unavailable)")))

(defun herdr-agents-session-latest (path)
  "Return the latest assistant text on PATH's active branch, or a fallback.
Thinking and tool blocks are excluded.  Empty messages are skipped."
  (condition-case nil
      (let ((entries (make-hash-table :test #'equal))
            (visited (make-hash-table :test #'equal))
            leaf)
        (herdr-agents-session--read-until
         path
         (lambda (entry)
           (when-let* ((id (alist-get 'id entry)))
             (puthash id entry entries)
             (setq leaf id))
           nil))
        (catch 'response
          (while (and leaf (not (gethash leaf visited)))
            (puthash leaf t visited)
            (let* ((entry (gethash leaf entries))
                   (text (herdr-agents-session--text entry "assistant" "\n")))
              (when text (throw 'response text))
              (setq leaf (alist-get 'parentId entry))))
          "(no response)"))
    (error "(response unavailable)")))

(provide 'herdr-agents-session)
;;; herdr-agents-session.el ends here
