;;; agent-shell-reopen-tests.el --- Tests for shells in the desktop -*- lexical-binding: t; -*-

(eval-when-compile
  (require 'cl-lib))
(require 'ert)
(require 'desktop)
(require 'agent-shell)
(require 'agent-shell-reopen)
(require 'agent-shell-sandbox
         (expand-file-name "agent-shell-sandbox.el"
                           (file-name-directory (or load-file-name buffer-file-name))))

;;; Code:

(defmacro agent-shell-reopen-tests--with-desktop (directory resumed &rest body)
  "Run BODY with `agent-shell-reopen-mode' on and the desktop in DIRECTORY.

There are two agents, `one' and `two', whose shells push the ID of the
session they'd resume to RESUMED."
  (declare (indent 2))
  `(agent-shell-sandbox ,directory
     (let* ((,resumed nil)
            (agent-shell-agent-configs
             (list (agent-shell-sandbox-config :identifier 'one)
                   (agent-shell-sandbox-config :identifier 'two)))
            (agent-shell-reopen-hold-function nil)
            (desktop-buffer-mode-handlers desktop-buffer-mode-handlers)
            (desktop-minor-mode-handlers desktop-minor-mode-handlers)
            (desktop-dirname nil)
            (desktop-file-modtime nil)
            (desktop-file-checksum nil)
            (desktop-io-file-version nil)
            (desktop-saved-frameset nil)
            (desktop-restore-frames nil)
            (desktop-restore-eager t)
            (desktop-save-hook nil)
            (desktop-after-read-hook nil)
            (desktop-delay-hook nil)
            (desktop-globals-to-save nil)
            (desktop-buffer-args-list nil)
            (desktop-auto-save-timer nil)
            (desktop-lazy-timer nil))
       (cl-letf (((symbol-function 'agent-shell--handle)
                  (cl-function
                   (lambda (&key shell-buffer &allow-other-keys)
                     (with-current-buffer shell-buffer
                       (push (map-elt agent-shell--state :resume-session-id) ,resumed))))))
         (unwind-protect
             (progn
               (agent-shell-reopen-mode 1)
               ,@body)
           (agent-shell-reopen-mode -1)
           (when desktop-lazy-timer
             (cancel-timer desktop-lazy-timer)))))))

(cl-defun agent-shell-reopen-tests--entry (&key (agent 'one) directory session-id)
  "Return the desktop entry of an AGENT shell in DIRECTORY on SESSION-ID."
  (list :agent agent :directory directory :session-id session-id))

(defun agent-shell-reopen-tests--kill (buffer)
  "Kill the shell BUFFER, whatever it would ask."
  (with-current-buffer buffer
    (setq-local kill-buffer-query-functions nil)
    (kill-buffer buffer)))

(defun agent-shell-reopen-tests--saved-p (buffer)
  "Return non-nil if saving the desktop would write BUFFER."
  (let ((desktop-io-file-version desktop-native-file-version))
    (save-current-buffer
      ;; The first element is uniquify's base name, which saving drops.
      (apply #'desktop-save-buffer-p (cdr (desktop-buffer-info buffer))))))

(defun agent-shell-reopen-tests--read (directory)
  "Read DIRECTORY's desktop, which a batch Emacs refuses to."
  (let ((noninteractive nil))
    (desktop-read directory)))

(ert-deftest agent-shell-reopen-round-trip-test ()
  "Shells saved in a desktop come back with their session, undisplayed."
  (agent-shell-reopen-tests--with-desktop directory resumed
    (let ((names '("*one*" "*two*")))
      (dolist (name names)
        (with-current-buffer (agent-shell-reopen-buffer
                              nil name (agent-shell-reopen-tests--entry
                                        :directory directory :session-id name))
          (map-put! agent-shell--state :session (list (cons :id name)))))
      (desktop-save directory t)
      (with-temp-buffer
        (insert-file-contents (desktop-full-file-name directory))
        (should-not (search-forward ":client-maker" nil t)))
      (dolist (name names)
        (agent-shell-reopen-tests--kill name))
      (setq resumed nil
            desktop-dirname nil)
      (agent-shell-reopen-tests--read directory)
      (should (equal (sort resumed #'string<) names))
      (dolist (name names)
        (with-current-buffer name
          (should (derived-mode-p 'agent-shell-mode))
          (should (equal default-directory directory))
          (should (eq agent-shell-session-strategy 'new))
          ;; Not connected yet, it's saved with the same session.
          (should (equal (funcall desktop-save-buffer nil)
                         (agent-shell-reopen-tests--entry
                          :directory directory :session-id name))))))))

(ert-deftest agent-shell-reopen-saves-only-sessions-test ()
  "Shells and placeholders are saved only with a session, other buffers as ever."
  (agent-shell-reopen-tests--with-desktop directory resumed
    (let ((shell (lambda (state &optional entry)
                   (with-current-buffer (generate-new-buffer "*shell*")
                     (setq major-mode 'agent-shell-mode)
                     (setq-local agent-shell--state
                                 (append '((:agent-config . ((:identifier . one)))) state))
                     (setq-local agent-shell-reopen--entry entry)
                     (setq-local desktop-save-buffer #'agent-shell-reopen--save)
                     (current-buffer))))
          (entry (lambda (session-id)
                   (agent-shell-reopen-tests--entry
                    :directory directory :session-id session-id))))
      (dolist (case `((nil ,(funcall shell '((:session . ((:id))))))
                      (t ,(funcall shell '((:session . ((:id . "running"))))))
                      (t ,(funcall shell '((:session . ((:id))) (:resume-session-id . "resuming"))))
                      (t ,(funcall shell '((:session . ((:id)))) (funcall entry "restored")))
                      (t ,(agent-shell-reopen--make-placeholder
                           :name "*placeholder*" :entry (funcall entry "missing") :text ""))
                      (nil ,(agent-shell-reopen--make-placeholder
                             :name "*placeholder*" :entry (funcall entry nil) :text ""))))
        (should (eq (car case)
                    (and (agent-shell-reopen-tests--saved-p (cadr case)) t))))
      (let ((file (find-file-noselect (expand-file-name "notes" directory))))
        (should (agent-shell-reopen-tests--saved-p file))))))

(ert-deftest agent-shell-reopen-session-runs-once-test ()
  "A session already running is reused whatever its shell's name."
  (agent-shell-reopen-tests--with-desktop directory resumed
    (let* ((entry (agent-shell-reopen-tests--entry :directory directory :session-id "saved"))
           (running (agent-shell-reopen-buffer nil "*running*" entry)))
      (should (equal resumed '("saved")))
      (should (eq (agent-shell-reopen-buffer nil "*renamed*" entry) running))
      (with-current-buffer running
        (map-put! agent-shell--state :session (list (cons :id "saved"))))
      (should (eq (agent-shell-reopen-buffer nil "*renamed*" entry) running))
      (should (equal resumed '("saved")))
      ;; Another agent's session of that ID is another one.
      (should-not (eq running
                      (agent-shell-reopen-buffer
                       nil "*other*" (agent-shell-reopen-tests--entry
                                      :agent 'two :directory directory :session-id "saved")))))))

(ert-deftest agent-shell-reopen-retry-test ()
  "Retrying replaces a placeholder in its windows, or a shell never connected."
  (agent-shell-reopen-tests--with-desktop directory resumed
    (let* ((missing (file-name-as-directory (expand-file-name "missing" directory)))
           (entry (agent-shell-reopen-tests--entry :directory missing :session-id "saved"))
           (placeholder (agent-shell-reopen-buffer nil "*shell*" entry)))
      (with-current-buffer placeholder
        (should (eq major-mode 'agent-shell-reopen-pending-mode))
        (should (string-search "Not an existing directory" (buffer-string)))
        (should (equal (funcall desktop-save-buffer nil) entry))
        (should (eq (key-binding "g") #'agent-shell-reopen-retry)))
      (save-window-excursion
        (set-window-buffer (selected-window) placeholder)
        ;; Still missing.
        (with-current-buffer placeholder
          (agent-shell-reopen-retry))
        (should-not (buffer-live-p placeholder))
        (should (eq (window-buffer) (get-buffer "*shell*")))
        (make-directory missing)
        (with-current-buffer "*shell*"
          (agent-shell-reopen-retry))
        (should (equal resumed '("saved")))
        (should (eq (window-buffer) (get-buffer "*shell*")))
        (with-current-buffer "*shell*"
          (should (derived-mode-p 'agent-shell-mode))
          (setq-local kill-buffer-query-functions nil)
          (agent-shell-reopen-retry))
        (should (equal resumed '("saved" "saved")))
        (with-current-buffer "*shell*"
          (map-put! agent-shell--state :session (list (cons :id "saved")))
          (should-error (agent-shell-reopen-retry) :type 'user-error)))
      (with-temp-buffer
        (should-error (agent-shell-reopen-retry) :type 'user-error)))))

(ert-deftest agent-shell-reopen-unknown-agent-test ()
  "A shell whose agent isn't configured any more keeps its entry."
  (agent-shell-reopen-tests--with-desktop directory resumed
    (let ((entry (agent-shell-reopen-tests--entry
                  :agent 'missing :directory directory :session-id "saved")))
      (with-current-buffer (agent-shell-reopen-buffer nil "*shell*" entry)
        (should (string-search "Unknown agent: missing" (buffer-string)))
        (should (agent-shell-reopen-tests--saved-p (current-buffer)))
        (should (equal (funcall desktop-save-buffer nil) entry))
        (should (eq (alist-get major-mode desktop-buffer-mode-handlers)
                    #'agent-shell-reopen-buffer))))))

(ert-deftest agent-shell-reopen-held-shell-starts-when-ready-test ()
  "Only a held agent's shell waits, and it starts in its place once ready."
  (agent-shell-reopen-tests--with-desktop directory resumed
    (let* ((start nil)
           (agent-shell-reopen-hold-function
            (lambda (agent function)
              (when (eq agent 'one)
                (setq start function)
                "Waiting for a password.")))
           (held-entry (agent-shell-reopen-tests--entry :directory directory :session-id "a"))
           (held (agent-shell-reopen-buffer nil "*held*" held-entry))
           (other (agent-shell-reopen-buffer
                   nil "*other*" (agent-shell-reopen-tests--entry
                                  :agent 'two :directory directory :session-id "b"))))
      (with-current-buffer held
        (should (eq major-mode 'agent-shell-reopen-pending-mode))
        (should (equal (buffer-string) "Waiting for a password."))
        (should (equal (funcall desktop-save-buffer nil) held-entry)))
      (with-current-buffer other
        (should (derived-mode-p 'agent-shell-mode)))
      (should (equal resumed '("b")))
      (save-window-excursion
        (set-window-buffer (selected-window) held)
        ;; The function still holds the agent, as when what it waits for failed.
        (funcall start)
        (should-not (buffer-live-p held))
        (should (eq (window-buffer) (get-buffer "*held*"))))
      (with-current-buffer "*held*"
        (should (derived-mode-p 'agent-shell-mode)))
      (should (equal resumed '("a" "b"))))))

(ert-deftest agent-shell-reopen-held-shell-starts-once-test ()
  "A held shell started by hand, or killed, isn't started again when ready."
  (agent-shell-reopen-tests--with-desktop directory resumed
    (let* ((starts nil)
           (agent-shell-reopen-hold-function
            (lambda (_agent start)
              (push start starts)
              "Waiting."))
           (hold (lambda (session-id)
                   (agent-shell-reopen-buffer
                    nil "*held*" (agent-shell-reopen-tests--entry
                                  :directory directory :session-id session-id)))))
      (with-current-buffer (funcall hold "a")
        (call-interactively (key-binding "g")))
      (should (equal resumed '("a")))
      (kill-buffer (funcall hold "b"))
      (should (length= starts 2))
      (seq-do #'funcall starts)
      (should (equal resumed '("a"))))))

(ert-deftest agent-shell-reopen-failed-entry-keeps-reading-test ()
  "A placeholder, refusing the shell's chat mode, doesn't end the restore."
  (agent-shell-reopen-tests--with-desktop directory resumed
    (with-temp-file (expand-file-name desktop-base-file-name directory)
      (insert ";; -*- mode: emacs-lisp; lexical-binding:t; coding: utf-8-emacs; -*-\n")
      (pcase-dolist (`(,name ,path) `(("*gone*" ,(expand-file-name "gone/" directory))
                                      ("*there*" ,directory)))
        (prin1 `(desktop-create-buffer
                 208 nil ,name 'agent-shell-mode '(agent-shell-chat-mode visual-line-mode)
                 1 '(1 nil) nil
                 ',(agent-shell-reopen-tests--entry :directory path :session-id name)
                 nil nil)
               (current-buffer))
        (insert "\n")))
    (agent-shell-reopen-tests--read directory)
    (with-current-buffer "*gone*"
      (should (eq major-mode 'agent-shell-reopen-pending-mode))
      (should-not (bound-and-true-p agent-shell-chat-mode))
      (should visual-line-mode))
    (with-current-buffer "*there*"
      (should (derived-mode-p 'agent-shell-mode))
      (should agent-shell-chat-mode)
      (should visual-line-mode))))

(ert-deftest agent-shell-reopen-resume-is-never-a-new-session-test ()
  "A restored shell that can't resume fails, keeping its session."
  (dolist (supported '(t nil))
    (agent-shell-reopen-tests--with-desktop directory resumed
      (let ((entry (agent-shell-reopen-tests--entry
                    :directory directory :session-id "saved"))
            (sent nil))
        (with-current-buffer (agent-shell-reopen-buffer nil "*shell*" entry)
          (map-put! agent-shell--state :supports-session-load supported)
          (cl-letf (((symbol-function 'agent-shell--send-request)
                     (cl-function
                      (lambda (&key request on-failure &allow-other-keys)
                        (push (list (map-elt request :method)
                                    (map-nested-elt request '(:params sessionId)))
                              sent)
                        (funcall on-failure '((message . "No such session")) nil)))))
            (agent-shell--initiate-session :shell-buffer (current-buffer)
                                           :on-session-init #'ignore))
          (should (equal sent (when supported '(("session/load" "saved")))))
          (should (eq (agent-shell-status) 'failed))
          (should (agent-shell-reopen-tests--saved-p (current-buffer)))
          (should (equal (funcall desktop-save-buffer nil) entry)))))))

(ert-deftest agent-shell-reopen-mode-off-test ()
  "Turning the mode off leaves nothing behind, and turning it on twice is harmless."
  (agent-shell-reopen-tests--with-desktop directory resumed
    (let ((shell (agent-shell--start :config (agent-shell-sandbox-config)
                                     :cwd directory :session-strategy 'new
                                     :new-session t :no-focus t)))
      (should (buffer-local-value 'desktop-save-buffer shell))
      (agent-shell-reopen-mode 1)
      (agent-shell-reopen-mode -1)
      (should-not (buffer-local-value 'desktop-save-buffer shell))
      (should-not (assq 'agent-shell-mode desktop-buffer-mode-handlers))
      (should-not (assq 'agent-shell-reopen-pending-mode desktop-buffer-mode-handlers))
      (should-not (assq 'agent-shell-chat-mode desktop-minor-mode-handlers))
      (should-not (memq #'agent-shell-reopen--enable-saving agent-shell-mode-hook))
      (should-not (advice-member-p #'agent-shell-reopen--worth-saving-p
                                   'desktop-save-buffer-p))
      ;; Shells already there are saved once it's on again.
      (agent-shell-reopen-mode 1)
      (should (buffer-local-value 'desktop-save-buffer shell)))))

(provide 'agent-shell-reopen-tests)

;;; agent-shell-reopen-tests.el ends here
