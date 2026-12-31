;;; agent-shell-hold-tests.el --- Tests for shells held back from starting -*- lexical-binding: t; -*-

(eval-when-compile
  (require 'cl-lib))
(require 'ert)
(require 'agent-shell)
(require 'agent-shell-hold)
(require 'agent-shell-sandbox
         (expand-file-name "agent-shell-sandbox.el"
                           (file-name-directory (or load-file-name buffer-file-name))))

;;; Code:

(defvar agent-shell-hold-tests--updating nil
  "Programs whose shells are held.")

(defvar agent-shell-hold-tests--started nil
  "Shells whose agent the handshake would have started, oldest first.")

(defmacro agent-shell-hold-tests--with-held-programs (directory programs &rest body)
  "Run BODY, which starts shells in DIRECTORY, with those of PROGRAMS held."
  (declare (indent 2))
  `(agent-shell-sandbox ,directory
     (let ((agent-shell-hold-tests--updating ,programs)
           (agent-shell-hold-tests--started nil)
           (agent-shell-hold-function
            (lambda (command)
              (when-let* ((program (seq-find (lambda (program) (member program command))
                                             agent-shell-hold-tests--updating)))
                (format "the update of %s" program)))))
       (cl-letf (((symbol-function 'agent-shell--send-request)
                  (cl-function
                   (lambda (&key state &allow-other-keys)
                     (setq agent-shell-hold-tests--started
                           (append agent-shell-hold-tests--started
                                   (list (map-elt state :buffer))))))))
         ,@body))))

(cl-defun agent-shell-hold-tests--start (&key directory command command-params)
  "Start a shell in DIRECTORY whose agent runs COMMAND with COMMAND-PARAMS."
  (agent-shell--start :config (agent-shell-sandbox-config
                               :command command :command-params command-params)
                      :cwd directory :session-strategy 'new
                      :new-session t :no-focus t))

(ert-deftest agent-shell-hold-until-released-test ()
  "Held shells say what they wait for, and start once released, others at once."
  (agent-shell-hold-tests--with-held-programs directory '("one-agent" "two-agent")
    (let ((one (agent-shell-hold-tests--start
                :directory directory :command "cat" :command-params '("one-agent")))
          (two (agent-shell-hold-tests--start
                :directory directory :command "cat" :command-params '("two-agent")))
          (other (agent-shell-hold-tests--start :directory directory :command "cat")))
      (agent-shell-sandbox-wait-until (lambda () agent-shell-hold-tests--started))
      (should (equal agent-shell-hold-tests--started (list other)))
      (with-current-buffer one
        (should (string-search "Waiting for the update of one-agent..." (buffer-string))))
      ;; The end of another wait leaves it held.
      (setq agent-shell-hold-tests--updating '("one-agent"))
      (agent-shell-release-held-shells)
      (agent-shell-sandbox-wait-until
       (lambda () (length= agent-shell-hold-tests--started 2)))
      (accept-process-output nil 0.05)
      (should (equal agent-shell-hold-tests--started (list other two)))
      (setq agent-shell-hold-tests--updating nil)
      (agent-shell-release-held-shells)
      (agent-shell-release-held-shells)
      (agent-shell-sandbox-wait-until
       (lambda () (length> agent-shell-hold-tests--started 2)))
      (accept-process-output nil 0.05)
      (should (equal agent-shell-hold-tests--started (list other two one))))))

(ert-deftest agent-shell-hold-times-out-test ()
  "A held shell starts once the wait passed, only once."
  (let ((agent-shell-hold-timeout 0.05))
    (agent-shell-hold-tests--with-held-programs directory '("one-agent")
      (let ((shell (agent-shell-hold-tests--start
                    :directory directory :command "cat" :command-params '("one-agent"))))
        (agent-shell-sandbox-wait-until (lambda () agent-shell-hold-tests--started))
        (with-current-buffer shell
          (should (string-search "Still waiting for the update of one-agent after 0 s; starting anyway..."
                                 (buffer-string))))
        (setq agent-shell-hold-tests--updating nil)
        (agent-shell-release-held-shells)
        (accept-process-output nil 0.05)
        (should (equal agent-shell-hold-tests--started (list shell)))))))

(ert-deftest agent-shell-hold-killed-shell-test ()
  "A held shell killed meanwhile never starts its agent, nor keeps a timer."
  (agent-shell-hold-tests--with-held-programs directory '("one-agent")
    (let* ((shell (agent-shell-hold-tests--start
                   :directory directory :command "cat" :command-params '("one-agent")))
           (timer (agent-shell-sandbox-wait-until
                   (lambda ()
                     (with-current-buffer shell
                       (map-nested-elt agent-shell--state '(:hold :timer)))))))
      (should (memq timer timer-list))
      (kill-buffer shell)
      (should-not (memq timer timer-list))
      (setq agent-shell-hold-tests--updating nil)
      (agent-shell-release-held-shells)
      (accept-process-output nil 0.05)
      (should-not agent-shell-hold-tests--started))))

(ert-deftest agent-shell-hold-missing-program-test ()
  "A shell may be held for the program its agent needs, missing until then."
  (agent-shell-hold-tests--with-held-programs directory '("agent-shell-missing-agent")
    (should (buffer-live-p (agent-shell-hold-tests--start
                            :directory directory :command "agent-shell-missing-agent")))
    (setq agent-shell-hold-tests--updating nil)
    (should-error (agent-shell-hold-tests--start
                   :directory directory :command "agent-shell-missing-agent"))))

(provide 'agent-shell-hold-tests)

;;; agent-shell-hold-tests.el ends here
