;;; agent-shell-connection-tests.el --- Tests for agents exiting under a shell -*- lexical-binding: t; -*-

(eval-when-compile
  (require 'cl-lib))
(require 'ert)
(require 'agent-shell)
(require 'agent-shell-connection)
(require 'agent-shell-sandbox
         (expand-file-name "agent-shell-sandbox.el"
                           (file-name-directory (or load-file-name buffer-file-name))))

;;; Code:

(defconst agent-shell-connection-tests--agent
  (expand-file-name "agent-shell-fake-agent.el"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "Program of the agent these tests run in a batch Emacs.")

(defmacro agent-shell-connection-tests--with-starting-shell (directory &rest body)
  "Run BODY in a shell starting the fake agent, whose files are in DIRECTORY."
  (declare (indent 1))
  `(agent-shell-sandbox ,directory
     (let ((debug-on-error nil)
           (agent-shell-session-restore-verbosity 'full))
       (with-current-buffer
           (agent-shell--start
            :config (agent-shell-sandbox-config
                     :command (expand-file-name invocation-name invocation-directory)
                     :command-params (list "-Q" "--batch"
                                           "-l" agent-shell-connection-tests--agent ,directory))
            :cwd ,directory :session-strategy 'new :new-session t :no-focus t)
         ,@body))))

(defmacro agent-shell-connection-tests--with-shell (directory &rest body)
  "Run BODY in a shell ready with the fake agent, whose files are in DIRECTORY."
  (declare (indent 1))
  `(agent-shell-connection-tests--with-starting-shell ,directory
     (agent-shell-connection-tests--wait-until-ready)
     ,@body))

(defun agent-shell-connection-tests--wait-until-ready ()
  "Wait until the current shell is ready for a prompt."
  (agent-shell-sandbox-wait-until
   (lambda ()
     (and (map-elt agent-shell--state :init-finished)
          (eq (agent-shell-status) 'ready)))))

(defun agent-shell-connection-tests--wait-until-disconnected ()
  "Wait until the current shell is disconnected."
  (agent-shell-sandbox-wait-until
   (lambda ()
     (and (eq (agent-shell-status) 'disconnected)
          (not (shell-maker-busy))))))

(defun agent-shell-connection-tests--exit-agent ()
  "Make the current shell's idle agent exit."
  (acp-send-notification :client (map-elt agent-shell--state :client)
                         :notification '((:method . "test/exit")))
  (agent-shell-connection-tests--wait-until-disconnected))

(defun agent-shell-connection-tests--submit (text)
  "Submit TEXT in the current shell, as a user does."
  (goto-char (point-max))
  (insert text)
  (agent-shell-submit))

(defun agent-shell-connection-tests--set (name directory)
  "Create the file NAME of DIRECTORY changing what the fake agent does."
  (write-region "" nil (expand-file-name name directory) nil 'silent))

(defun agent-shell-connection-tests--requests (directory)
  "Return the messages the fake agents of DIRECTORY received, as alists."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "requests.jsonl" directory))
    (seq-map (lambda (line) (json-parse-string line :object-type 'alist))
             (split-string (buffer-string) "\n" t))))

(defun agent-shell-connection-tests--methods (directory)
  "Return the methods of the messages the fake agents of DIRECTORY received."
  (seq-map (lambda (request) (map-elt request 'method))
           (agent-shell-connection-tests--requests directory)))

(defun agent-shell-connection-tests--prompts (directory)
  "Return the text of the prompts the fake agents of DIRECTORY received."
  (seq-keep (lambda (request)
              (when (equal (map-elt request 'method) "session/prompt")
                (map-nested-elt request '(params prompt 0 text))))
            (agent-shell-connection-tests--requests directory)))

(defmacro agent-shell-connection-tests--collecting-errors (errors &rest body)
  "Run BODY with ERRORS bound to the current shell's error messages, newest first."
  (declare (indent 1))
  `(let ((,errors nil))
     (agent-shell-subscribe-to
      :shell-buffer (current-buffer)
      :event 'error
      :on-event (lambda (event) (push (map-nested-elt event '(:data :message)) ,errors)))
     ,@body))

(ert-deftest agent-shell-connection-idle-exit-resumes-conversation-test ()
  "The prompt after an agent's exit resumes the same conversation, then is sent."
  (agent-shell-connection-tests--with-shell directory
    (let ((client (map-elt agent-shell--state :client)))
      (goto-char (point-max))
      (insert "kept draft")
      (map-put! agent-shell--state :pending-prompts (list "kept in queue"))
      (agent-shell-connection-tests--exit-agent)
      (should (string-match-p "\\`Adapter disconnected: .*(exit 7)\\'"
                              (map-elt agent-shell--state :connection-error)))
      (should (<= (- (float-time) (map-elt agent-shell--state :connection-since)) 60))
      (should (equal (agent-shell--prompt-input) "kept draft"))
      ;; Nothing queued starts the agent again.
      (agent-shell--prompt-queue-process-next)
      (should (equal (map-elt agent-shell--state :pending-prompts) '("kept in queue")))
      (map-put! agent-shell--state :pending-prompts nil)
      (agent-shell-submit)
      (should (eq (agent-shell-status) 'busy))
      (agent-shell-connection-tests--wait-until-ready)
      (should-not (eq client (map-elt agent-shell--state :client)))
      (dolist (key '(:connection-error :connection-since :connection-retrying :connection-config))
        (should-not (map-elt agent-shell--state key)))
      (should (equal (map-nested-elt agent-shell--state '(:session :id)) "saved-session"))
      (should (equal (agent-shell-connection-tests--methods directory)
                     '("initialize" "session/new" "test/exit"
                       "initialize" "session/resume" "session/prompt")))
      (should (equal (agent-shell-connection-tests--prompts directory) '("kept draft"))))))

(ert-deftest agent-shell-connection-crashed-prompt-is-not-sent-again-test ()
  "The prompt an agent exited on ends with an error, and only the next is sent."
  (agent-shell-connection-tests--with-shell directory
    (agent-shell-connection-tests--submit "crash")
    (agent-shell-connection-tests--wait-until-disconnected)
    (agent-shell-connection-tests--submit "next")
    (agent-shell-connection-tests--wait-until-ready)
    (should (equal (agent-shell-connection-tests--prompts directory) '("crash" "next")))))

(ert-deftest agent-shell-connection-failed-resume-can-be-retried-test ()
  "A conversation that can't be resumed is neither replaced nor sent the prompt."
  (agent-shell-connection-tests--with-shell directory
    (agent-shell-connection-tests--exit-agent)
    (agent-shell-connection-tests--set "reject-resume" directory)
    (agent-shell-connection-tests--submit "not sent")
    (agent-shell-connection-tests--wait-until-disconnected)
    (should (equal (agent-shell-connection-tests--methods directory)
                   '("initialize" "session/new" "test/exit" "initialize" "session/resume")))
    (should-not buffer-read-only)
    ;; Reloading still knows the conversation.
    (let ((reloaded nil))
      (cl-letf (((symbol-function 'agent-shell-restart)
                 (cl-function (lambda (&key session-id) (setq reloaded session-id)))))
        (agent-shell-reload))
      (should (equal reloaded "saved-session")))
    (delete-file (expand-file-name "reject-resume" directory))
    (agent-shell-connection-tests--submit "sent")
    (agent-shell-connection-tests--wait-until-ready)
    (should (equal (agent-shell-connection-tests--prompts directory) '("sent")))))

(ert-deftest agent-shell-connection-failed-launch-can-be-retried-test ()
  "An agent that can't start again leaves the shell its prompt."
  (agent-shell-connection-tests--with-shell directory
    (agent-shell-connection-tests--exit-agent)
    (let ((client-maker (map-elt agent-shell--state :client-maker)))
      (map-put! agent-shell--state :client-maker
                (lambda (_buffer) (acp-make-client :command "agent-shell-missing-agent")))
      (agent-shell-connection-tests--submit "not sent")
      (agent-shell-connection-tests--wait-until-disconnected)
      (should-not buffer-read-only)
      (map-put! agent-shell--state :client-maker client-maker))
    (agent-shell-connection-tests--submit "sent")
    (agent-shell-connection-tests--wait-until-ready)
    (should (equal (agent-shell-connection-tests--prompts directory) '("sent")))))

(ert-deftest agent-shell-connection-loading-does-not-replay-test ()
  "An agent that only loads sessions doesn't show the conversation twice."
  (agent-shell-connection-tests--with-shell directory
    (agent-shell-connection-tests--set "load-only" directory)
    (agent-shell-connection-tests--exit-agent)
    (agent-shell-connection-tests--submit "next")
    (agent-shell-connection-tests--wait-until-ready)
    (should (member "session/load" (agent-shell-connection-tests--methods directory)))
    (should (equal (agent-shell-connection-tests--prompts directory) '("next")))
    (should-not (string-search "REPLAYED" (buffer-string)))))

(ert-deftest agent-shell-connection-keeps-model-mode-and-options-test ()
  "The model, mode and options chosen are set again, also after a failed try."
  (agent-shell-connection-tests--with-shell directory
    (agent-shell-connection-tests--set "options" directory)
    (let ((config (map-elt agent-shell--state :agent-config)))
      (setf (map-elt (map-elt agent-shell--state :session) :config-options)
            '(((:id . "model") (:category . "model") (:current-value . "selected-model"))
              ((:id . "mode") (:category . "mode") (:current-value . "selected-mode"))
              ((:id . "effort") (:category . "thought_level") (:current-value . "high"))))
      (agent-shell-connection-tests--exit-agent)
      (agent-shell-connection-tests--set "reject-resume" directory)
      (agent-shell-connection-tests--submit "not sent")
      (agent-shell-connection-tests--wait-until-disconnected)
      (delete-file (expand-file-name "reject-resume" directory))
      (agent-shell-connection-tests--submit "sent")
      (agent-shell-connection-tests--wait-until-ready)
      (should (equal (agent-shell--current-model-id agent-shell--state) "selected-model"))
      (should (equal (agent-shell--current-mode-id agent-shell--state) "selected-mode"))
      (should (equal (map-elt (agent-shell--config-option-by-category
                               agent-shell--state "thought_level")
                              :current-value)
                     "high"))
      (should (eq config (map-elt agent-shell--state :agent-config))))))

(ert-deftest agent-shell-connection-keeps-model-and-mode-without-options-test ()
  "The model and mode are also asked of an agent offering no options."
  (agent-shell-connection-tests--with-shell directory
    (setf (map-elt (map-elt agent-shell--state :session) :model-id) "selected-model")
    (setf (map-elt (map-elt agent-shell--state :session) :mode-id) "selected-mode")
    (agent-shell-connection-tests--exit-agent)
    (agent-shell-connection-tests--submit "sent")
    (agent-shell-connection-tests--wait-until-ready)
    (should (equal (seq-keep (lambda (request)
                               (pcase (map-elt request 'method)
                                 ("session/set_model" (map-nested-elt request '(params modelId)))
                                 ("session/set_mode" (map-nested-elt request '(params modeId)))))
                             (agent-shell-connection-tests--requests directory))
                   '("selected-model" "selected-mode")))))

(ert-deftest agent-shell-connection-without-conversation-test ()
  "A shell with no conversation to resume says so, rather than starting one."
  (agent-shell-connection-tests--with-shell directory
    (agent-shell-connection-tests--exit-agent)
    (setf (map-elt (map-elt agent-shell--state :session) :id) nil)
    (agent-shell-connection-tests--submit "not sent")
    (should (string-search "no conversation to resume"
                           (map-elt agent-shell--state :connection-error)))
    (should-not (shell-maker-busy))
    (should-not (agent-shell-connection-tests--prompts directory))))

(ert-deftest agent-shell-connection-unreported-exit-test ()
  "A prompt submitted before the agent's exit was reported reconnects too."
  (agent-shell-connection-tests--with-shell directory
    (let ((process (map-nested-elt agent-shell--state '(:client :process))))
      ;; What reports the exit runs late, or never.
      (set-process-sentinel process #'ignore)
      (delete-process process)
      (should (eq (agent-shell-status) 'ready))
      (agent-shell-connection-tests--submit "sent")
      (agent-shell-connection-tests--wait-until-ready)
      (should (equal (agent-shell-connection-tests--prompts directory) '("sent"))))))

(ert-deftest agent-shell-connection-insertion-reconnects-test ()
  "Text submitted from outside a disconnected shell reconnects it."
  (agent-shell-connection-tests--with-shell directory
    (agent-shell-connection-tests--exit-agent)
    (agent-shell--insert-to-shell-buffer
     :shell-buffer (current-buffer) :text "sent" :submit t :no-focus t)
    (agent-shell-connection-tests--wait-until-ready)
    (should (equal (agent-shell-connection-tests--prompts directory) '("sent")))))

(ert-deftest agent-shell-connection-start-handler-error-fails-shell-test ()
  "An error handling a response a start waits for fails the shell."
  (cl-letf (((symbol-function 'agent-shell--initiate-session)
             (lambda (&rest _) (error "Broken start"))))
    (agent-shell-connection-tests--with-starting-shell directory
      (agent-shell-connection-tests--collecting-errors errors
        (let ((process (map-nested-elt agent-shell--state '(:client :process))))
          (agent-shell-sandbox-wait-until (lambda () (map-elt agent-shell--state :failure)))
          (should (equal errors '("Broken start")))
          (should (string-search "Broken start" (map-elt agent-shell--state :failure)))
          (should (eq (agent-shell-status) 'failed))
          (agent-shell-sandbox-wait-until (lambda () (not (process-live-p process)))))))))

(ert-deftest agent-shell-connection-optional-step-error-fails-shell-test ()
  "A start going on whether a step succeeds fails once both ways signal errors."
  (agent-shell-connection-tests--with-starting-shell directory
    (map-put! agent-shell--state :agent-config
              (append (list (cons :default-model-id (lambda () "selected-model"))
                            (cons :default-config-options
                                  (lambda ()
                                    (when (map-elt agent-shell--state :set-model)
                                      (error "Broken option")))))
                      (seq-remove (lambda (field)
                                    (memq (car field) '(:default-model-id :default-config-options)))
                                  (map-elt agent-shell--state :agent-config))))
    (agent-shell-connection-tests--collecting-errors errors
      (agent-shell-sandbox-wait-until (lambda () (map-elt agent-shell--state :failure)))
      (should (equal errors '("Broken option")))
      (should (equal (map-elt agent-shell--state :failure)
                     "Couldn't start the session: Broken option")))))

(ert-deftest agent-shell-connection-reconnect-handler-error-test ()
  "An error while reconnecting leaves the shell disconnected with its prompt."
  (agent-shell-connection-tests--with-shell directory
    (agent-shell-connection-tests--exit-agent)
    (cl-letf (((symbol-function 'agent-shell--initiate-session-resume-by-id)
               (lambda (&rest _) (error "Broken resume"))))
      (agent-shell-connection-tests--submit "not sent")
      (agent-shell-connection-tests--wait-until-disconnected)
      (should (equal (map-elt agent-shell--state :connection-error) "Broken resume"))
      (should-not buffer-read-only))
    (agent-shell-connection-tests--submit "sent")
    (agent-shell-connection-tests--wait-until-ready)
    (should (equal (agent-shell-connection-tests--prompts directory) '("sent")))))

(ert-deftest agent-shell-connection-turn-handler-error-ends-turn-test ()
  "An error handling the end of a turn shows and ends it, and the next one runs.
The first function fails the turn's success alone, the second its failure too."
  (dolist (function '(agent-shell--update-usage-fragment agent-shell--flush-stream-render))
    (agent-shell-connection-tests--with-shell directory
      (agent-shell-connection-tests--collecting-errors errors
        (cl-letf (((symbol-function function) (lambda (&rest _) (error "Broken render"))))
          (agent-shell-connection-tests--submit "first")
          (should (shell-maker-busy))
          (agent-shell-sandbox-wait-until (lambda () (not (shell-maker-busy)))))
        (should (equal errors '("Broken render")))
        (should (eq (agent-shell-status) 'ready))
        (agent-shell-connection-tests--submit "second")
        (agent-shell-connection-tests--wait-until-ready)
        (should (equal errors '("Broken render")))))))

(ert-deftest agent-shell-connection-submit-error-ends-turn-test ()
  "An error sending a prompt is signaled, and leaves the shell ready."
  (agent-shell-connection-tests--with-shell directory
    (cl-letf (((symbol-function 'agent-shell--send-command)
               (lambda (&rest _) (error "Broken send"))))
      (should (equal (should-error (agent-shell-connection-tests--submit "not sent"))
                     '(error "Broken send"))))
    (should (eq (agent-shell-status) 'ready))
    (should (process-live-p (map-nested-elt agent-shell--state '(:client :process))))
    (agent-shell-connection-tests--submit "sent")
    (agent-shell-connection-tests--wait-until-ready)
    (should (equal (agent-shell-connection-tests--prompts directory) '("sent")))))

(ert-deftest agent-shell-connection-replaced-client-changes-nothing-test ()
  "What a replaced client still answers doesn't reach the shell."
  (let* ((old-client (acp-make-client :command "unused"))
         (state (agent-shell--make-state))
         (sent nil)
         (called nil))
    (map-put! state :client old-client)
    (cl-letf (((symbol-function 'acp-send-request)
               (lambda (&rest args) (setq sent args))))
      (agent-shell--send-request :state state :client old-client
                                 :request '((:method . "initialize"))
                                 :on-success (lambda (_acp-response) (setq called t))
                                 :on-failure (lambda (&rest _) (setq called t))))
    (map-put! state :client (acp-make-client :command "unused"))
    (map-put! state :active-requests '(new-request))
    (funcall (plist-get sent :on-success) nil)
    (funcall (plist-get sent :on-failure) nil nil)
    (should-not called)
    (should (equal (map-elt state :active-requests) '(new-request)))))

(ert-deftest agent-shell-connection-unsent-request-fails-once-test ()
  "A request that can't be sent fails once, or signals without :on-failure."
  (let* ((client (acp-make-client :command "unused"))
         (state (agent-shell--make-state))
         (sent nil)
         (failures nil))
    (map-put! state :client client)
    (cl-letf (((symbol-function 'acp-send-request)
               (lambda (&rest args)
                 (setq sent args)
                 (error "Process not running"))))
      (agent-shell--send-request :state state :client client
                                 :request '((:method . "initialize"))
                                 :on-failure (lambda (acp-error _raw-message)
                                               (push (map-elt acp-error 'message) failures)))
      ;; Its exit then fails what was pending.
      (funcall (plist-get sent :on-failure) '((message . "Agent process ended")) nil)
      (should (equal failures '("Process not running")))
      (should-error (agent-shell--send-request :state state :client client
                                               :request '((:method . "initialize"))))
      (should-not (map-elt state :active-requests)))))

(provide 'agent-shell-connection-tests)

;;; agent-shell-connection-tests.el ends here
