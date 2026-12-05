;;; run-herdr-agents-tests.el --- Run all Herdr tests -*- lexical-binding: t; -*-

;;; Commentary:
;; Load this file through emacsclient and call `herdr-agents-run-tests'.
;; The existing Emacs server is never terminated.

;;; Code:

(require 'ert)

(defconst herdr-agents-tests-directory
  (file-name-directory (or load-file-name buffer-file-name)))

(defun herdr-agents-run-tests ()
  "Load Herdr sources and all their tests, then return a result summary."
  (interactive)
  (let ((lisp-directory (expand-file-name "../lisp/" herdr-agents-tests-directory)))
    (dolist (name '("herdr-agents-session" "herdr-agents" "herdr-agents-prompt"))
      (load (expand-file-name (concat name ".el") lisp-directory) nil t)))
  ;; A persistent server may still hold tests removed or renamed on disk.
  (dolist (test (ert-select-tests "\\`herdr-agents-" t))
    (ert-delete-test (ert-test-name test)))
  (dolist (file (directory-files herdr-agents-tests-directory t
                                 "\\`herdr-agents.*-test\\.el\\'"))
    (load file nil t))
  (let ((stats (ert-run-tests-batch "\\`herdr-agents-")))
    (list :passed (ert-stats-completed-expected stats)
          :failed (ert-stats-completed-unexpected stats))))

(provide 'run-herdr-agents-tests)
;;; run-herdr-agents-tests.el ends here
