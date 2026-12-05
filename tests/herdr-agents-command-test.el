;;; herdr-agents-command-test.el --- CLI lifecycle tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'herdr-agents)

(defmacro herdr-agents-command-test-with-cli (&rest body)
  "Run BODY with a local Herdr executable that never contacts Herdr."
  (declare (indent 0) (debug t))
  `(let* ((directory (make-temp-file "herdr-cli-test" t))
          (program (expand-file-name "herdr" directory))
          (exec-path (cons directory exec-path)))
     (unwind-protect
         (progn
           (with-temp-file program
             (insert "#!/bin/sh\ncase \"$1\" in\n"
                     "ok) printf '{\"result\":\"ok\"}\\n' ;;\n"
                     "invalid) printf 'not json\\n' ;;\n"
                     "fail) printf 'command rejected\\n' >&2; exit 1 ;;\n"
                     "slow) sleep 0.1; printf '{\"result\":\"ok\"}\\n' ;;\n"
                     "esac\n"))
           (set-file-modes program #o700)
           ,@body)
       (delete-directory directory t))))

(defun herdr-agents-command-test-wait (process)
  "Wait at most three seconds for PROCESS and its sentinel."
  (let ((deadline (+ (float-time) 3))
        (output (process-buffer process)))
    ;; Separate stderr processes must also drain before the sentinel runs.
    (while (and (or (process-live-p process) (buffer-live-p output))
                (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (when (or (process-live-p process) (buffer-live-p output))
      (delete-process process)
      (ert-fail "CLI test timed out"))))

(ert-deftest herdr-agents-command-test-success-and-cleanup ()
  (herdr-agents-command-test-with-cli
    (with-temp-buffer
      (let ((owner (current-buffer)) result failed)
        (herdr-agents--run
         '("ok")
         (lambda (data)
           (should (eq (current-buffer) owner))
           (should-not herdr-agents--process)
           (setq result data))
         (lambda (reason) (setq failed reason)))
        (let* ((process herdr-agents--process)
               (output (process-buffer process)))
          (herdr-agents-command-test-wait process)
          (should (equal (alist-get 'result result) "ok"))
          (should-not failed)
          (should-not (buffer-live-p output))
          (should-not herdr-agents--process))))))

(ert-deftest herdr-agents-command-test-errors ()
  (herdr-agents-command-test-with-cli
    (dolist (command '("fail" "invalid"))
      (with-temp-buffer
        (let (result failed)
          (herdr-agents--run (list command)
                            (lambda (data) (setq result data))
                            (lambda (reason) (setq failed reason)))
          (herdr-agents-command-test-wait herdr-agents--process)
          (should-not result)
          (should (stringp failed))
          (should-not herdr-agents--process))))))

(ert-deftest herdr-agents-command-test-startup-failure ()
  (herdr-agents-command-test-with-cli
    (with-temp-buffer
      (let (failed)
        (cl-letf (((symbol-function 'make-process)
                   (lambda (&rest _) (signal 'file-error '("Cannot start CLI")))))
          (herdr-agents--run '("ok") #'ignore
                            (lambda (reason) (setq failed reason))))
        (should (string-match-p "Cannot start CLI" failed))
        (should-not herdr-agents--process)))))

(ert-deftest herdr-agents-command-test-callback-failure-is-not-delivery-failure ()
  (herdr-agents-command-test-with-cli
    (with-temp-buffer
      (let (failed callback-ran)
        (herdr-agents--run
         '("ok")
         (lambda (_data)
           (setq callback-ran t)
           (error "Display failed after success"))
         (lambda (reason) (setq failed reason)))
        (herdr-agents-command-test-wait herdr-agents--process)
        (should callback-ran)
        (should-not failed)
        (should-not herdr-agents--process)))))

(ert-deftest herdr-agents-command-test-owner-killed ()
  (herdr-agents-command-test-with-cli
    (let ((owner (generate-new-buffer " *herdr-cli-owner*"))
          process output callback-ran)
      (unwind-protect
          (progn
            (with-current-buffer owner
              (herdr-agents--run '("slow")
                                (lambda (_) (setq callback-ran t)))
              (setq process herdr-agents--process
                    output (process-buffer process)))
            (kill-buffer owner)
            (herdr-agents-command-test-wait process)
            (should-not callback-ran)
            (should-not (buffer-live-p output)))
        (when (buffer-live-p owner) (kill-buffer owner))))))

(ert-deftest herdr-agents-command-test-waits-for-sentinel ()
  (herdr-agents-command-test-with-cli
    (with-temp-buffer
      (herdr-agents--run '("ok") #'ignore)
      (let* ((process herdr-agents--process)
             (sentinel (process-sentinel process))
             (deadline (+ (float-time) 3))
             started)
        (unwind-protect
            (progn
              (set-process-sentinel process #'ignore)
              (while (and (process-live-p process) (< (float-time) deadline))
                (accept-process-output nil 0.02))
              (should-not (process-live-p process))
              (cl-letf (((symbol-function 'make-process)
                         (lambda (&rest _)
                           (setq started t)
                           (error "Started before previous completion was handled"))))
                (should-error (herdr-agents--run '("ok") #'ignore) :type 'user-error))
              (should-not started))
          (set-process-sentinel process sentinel)
          (funcall sentinel process "finished\n"))))))

(provide 'herdr-agents-command-test)
;;; herdr-agents-command-test.el ends here
