;;; agent-shell-sandbox.el --- Run real shells away from the user's data -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; Tests that start a shell through `agent-shell--start' run it in
;; `agent-shell-sandbox', which keeps every file in a temporary directory,
;; fails on any question and leaves no buffer or process behind.

;;; Code:

(eval-when-compile
  (require 'cl-lib))
(require 'ert)
(require 'agent-shell)

(defmacro agent-shell-sandbox (directory &rest body)
  "Run BODY with DIRECTORY bound to a new directory holding all of its files.

Buffers BODY leaves behind are killed, their processes awaited and
DIRECTORY deleted.  Asking anything, or displaying a shell, fails."
  (declare (indent 1))
  (let ((before (make-symbol "before")))
    `(let* ((,directory (file-name-as-directory
                         (file-truename (make-temp-file "agent-shell-sandbox-" t))))
            (,before (buffer-list))
            (default-directory ,directory)
            (user-emacs-directory ,directory)
            (shell-maker-root-path ,directory)
            (agent-shell-cwd-function nil)
            (agent-shell-path-resolver-function nil)
            (agent-shell-transcript-file-path-function
             #'agent-shell--default-transcript-file-path)
            (agent-shell-dot-subdir-function #'agent-shell--dot-subdir-in-repo)
            (agent-shell-header-style nil)
            (agent-shell-show-busy-indicator nil)
            (agent-shell-inhibit-system-sleep nil)
            (agent-shell-chat-mode-enabled nil)
            (agent-shell-file-completion-enabled nil)
            (agent-shell-mcp-servers nil)
            (agent-shell-command-prefix nil)
            (agent-shell-mode-hook nil)
            (acp--shutdown-grace-period 0))
       (cl-letf (((symbol-function 'agent-shell--display-buffer)
                  (lambda (buffer &rest _) (ert-fail (list "Displayed" buffer))))
                 ((symbol-function 'y-or-n-p)
                  (lambda (prompt) (ert-fail (list "Asked" prompt))))
                 ((symbol-function 'yes-or-no-p)
                  (lambda (prompt) (ert-fail (list "Asked" prompt)))))
         (unwind-protect
             (progn ,@body)
           (agent-shell-sandbox--clean-up
            (seq-difference (buffer-list) ,before #'eq) ,directory))))))

(defun agent-shell-sandbox--clean-up (buffers directory)
  "Kill BUFFERS without asking, then delete DIRECTORY."
  (let ((processes (seq-filter (lambda (process)
                                 (memq (process-buffer process) buffers))
                               (process-list))))
    (dolist (buffer (seq-filter #'buffer-live-p buffers))
      (with-current-buffer buffer
        (setq-local kill-buffer-query-functions nil)
        (set-buffer-modified-p nil)
        ;; A failed shell is read-only, where its process's end is written.
        (let ((inhibit-read-only t))
          (kill-buffer buffer))))
    (agent-shell-sandbox-wait-until
     (lambda () (not (seq-some #'process-live-p processes)))))
  ;; Windows keeps a directory a process just left busy for a moment.
  (let ((deadline (+ (float-time) 5))
        (deleted nil))
    (while (not deleted)
      (condition-case err
          (progn
            (delete-directory directory t)
            (setq deleted t))
        (file-error
         (when (> (float-time) deadline)
           (signal (car err) (cdr err)))
         (accept-process-output nil 0.02))))))

(defun agent-shell-sandbox-wait-until (predicate)
  "Run timers and processes until PREDICATE returns non-nil, and return that.
Fail when it doesn't within 10 seconds."
  (let ((value nil))
    (with-timeout (10 (ert-fail (list "Timed out waiting" predicate)))
      (while (not (setq value (funcall predicate)))
        (accept-process-output nil 0.01)))
    value))

(cl-defun agent-shell-sandbox-config (&key (identifier 'sandbox) (command "cat") command-params)
  "Return an agent config named IDENTIFIER, running COMMAND with COMMAND-PARAMS."
  (agent-shell-make-agent-config
   :identifier identifier
   :buffer-name (symbol-name identifier)
   :mode-line-name (symbol-name identifier)
   :shell-prompt "> "
   :shell-prompt-regexp "^> "
   :client-maker (lambda (buffer)
                   (acp-make-client :command command
                                    :command-params command-params
                                    :context-buffer buffer))))

(provide 'agent-shell-sandbox)

;;; agent-shell-sandbox.el ends here
