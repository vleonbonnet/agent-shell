;;; agent-shell-restored-state-tests.el --- Tests for shells losing shell-maker's state -*- lexical-binding: t; -*-

(eval-when-compile
  (require 'cl-lib))
(require 'ert)
(require 'agent-shell)
(require 'agent-shell-sandbox
         (expand-file-name "agent-shell-sandbox.el"
                           (file-name-directory (or load-file-name buffer-file-name))))

;;; Code:

(defmacro agent-shell-restored-state-tests--with-shell (sent &rest body)
  "Run BODY in a ready shell whose agent adds each prompt to SENT."
  (declare (indent 1))
  `(agent-shell-sandbox directory
     (cl-letf (((symbol-function 'agent-shell--handle)
                (cl-function (lambda (&key command &allow-other-keys)
                               (when command
                                 (push command ,sent))))))
       (with-current-buffer (agent-shell--start :config (agent-shell-sandbox-config)
                                                :cwd directory :session-strategy 'new
                                                :new-session t :no-focus t)
         (map-put! agent-shell--state :session (list (cons :id "abc")))
         ,@body))))

(defun agent-shell-restored-state-tests--lose-state ()
  "Clear the current buffer's shell-maker variables, as unloading it does."
  (kill-local-variable 'shell-maker--config)
  (kill-local-variable 'shell-maker--busy))

(ert-deftest agent-shell-restored-state-submit-test ()
  "A shell that lost its state sends the next prompt."
  (let ((sent nil))
    (agent-shell-restored-state-tests--with-shell sent
      (agent-shell-restored-state-tests--lose-state)
      (goto-char (point-max))
      (insert "hello")
      (agent-shell-submit)
      (should shell-maker--config)
      (should (equal sent '("hello"))))))

(ert-deftest agent-shell-restored-state-insert-and-navigate-test ()
  "A shell that lost its state takes inserted text and finds its items."
  (let ((sent nil))
    (agent-shell-restored-state-tests--with-shell sent
      (agent-shell-restored-state-tests--lose-state)
      (agent-shell--insert-to-shell-buffer
       :shell-buffer (current-buffer) :text "hello" :no-focus t)
      (should shell-maker--config)
      (should (string-suffix-p "hello" (buffer-string)))
      (dolist (command '(agent-shell-next-item agent-shell-previous-item))
        (agent-shell-restored-state-tests--lose-state)
        (goto-char (point-min))
        (let ((last-command-event ?\t))
          (funcall command))
        (should shell-maker--config))
      (should-not sent))))

(ert-deftest agent-shell-restored-state-busy-test ()
  "The restored state is busy only while a request is in flight."
  (let ((sent nil))
    (agent-shell-restored-state-tests--with-shell sent
      (dolist (busy '(nil t))
        (agent-shell-restored-state-tests--lose-state)
        (setq-local shell-maker--busy (not busy))
        (map-put! agent-shell--state :active-requests
                  (when busy '(((:method . "session/prompt")))))
        (agent-shell--restore-shell-maker-state)
        (should (eq (shell-maker-busy) busy)))
      (map-put! agent-shell--state :active-requests nil))))

(provide 'agent-shell-restored-state-tests)

;;; agent-shell-restored-state-tests.el ends here
