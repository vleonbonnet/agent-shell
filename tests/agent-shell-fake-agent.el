;;; agent-shell-fake-agent.el --- An ACP agent for tests, run as a process -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; Tests of a shell and its agent's process run this in a batch Emacs:
;;
;;   emacs -Q --batch -l agent-shell-fake-agent.el DIRECTORY
;;
;; It speaks ACP on its standard streams, uses no model and appends each
;; message received to DIRECTORY/requests.jsonl.  These files in
;; DIRECTORY change what it does, read again for each message:
;;
;;   reject-resume  refuse to resume or load the session
;;   load-only      load sessions rather than resume them
;;   options        offer a model, a mode and an effort to choose from
;;   hold-prompts   leave prompts unanswered
;;
;; The prompt "crash" and the notification "test/exit" make it exit.

;;; Code:

(require 'json)
(require 'map)
(require 'seq)

(defvar agent-shell-fake-agent--directory (pop command-line-args-left)
  "Directory of the request log and of the files changing the behavior.")

(defvar agent-shell-fake-agent--initialized nil
  "Non-nil once initialized, before which any other request is an error.")

(defvar agent-shell-fake-agent--options
  (list (list "model" "model" "default-model" "selected-model")
        (list "mode" "mode" "default-mode" "selected-mode")
        (list "effort" "thought_level" "low" "high"))
  "Options as (ID CATEGORY CURRENT OTHER).")

(defun agent-shell-fake-agent--set-p (name)
  "Return non-nil if the behavior file NAME exists."
  (file-exists-p (expand-file-name name agent-shell-fake-agent--directory)))

(defun agent-shell-fake-agent--send (message)
  "Send MESSAGE, an alist."
  (princ (concat (json-serialize message) "\n"))
  (flush-standard-output))

(defun agent-shell-fake-agent--exit (code text)
  "Write TEXT to stderr and exit with CODE."
  (princ text #'external-debugging-output)
  (kill-emacs code))

(defun agent-shell-fake-agent--session-options ()
  "Return the result holding the options offered, if any."
  (when (agent-shell-fake-agent--set-p "options")
    `((configOptions
       . ,(vconcat
           (seq-map (pcase-lambda (`(,id ,category ,current ,other))
                      `((id . ,id) (name . ,id) (category . ,category) (type . "select")
                        (currentValue . ,current)
                        (options . ,(vconcat (seq-map (lambda (value)
                                                        `((value . ,value) (name . ,value)))
                                                      (list current other))))))
                    agent-shell-fake-agent--options))))))

(defun agent-shell-fake-agent--answer (method params)
  "Return the answer to METHOD with PARAMS, as (result . ALIST) or (error . ALIST).
Nil leaves the request unanswered."
  (pcase method
    ((guard (not (or agent-shell-fake-agent--initialized (equal method "initialize"))))
     '(error . ((code . -32600) (message . "Not initialized"))))
    ("initialize"
     (setq agent-shell-fake-agent--initialized t)
     `(result . ((protocolVersion . 1)
                 (agentCapabilities
                  . ((loadSession . t)
                     (sessionCapabilities
                      . ,(unless (agent-shell-fake-agent--set-p "load-only")
                           '((resume . nil)))))))))
    ("session/new"
     '(result . ((sessionId . "saved-session"))))
    ((or "session/load" "session/resume")
     (if (or (agent-shell-fake-agent--set-p "reject-resume")
             (not (equal (map-elt params 'sessionId) "saved-session")))
         '(error . ((code . -32602) (message . "No such session")))
       (when (equal method "session/load")
         (agent-shell-fake-agent--send
          '((jsonrpc . "2.0")
            (method . "session/update")
            (params . ((sessionId . "saved-session")
                       (update . ((sessionUpdate . "agent_message_chunk")
                                  (content . ((type . "text") (text . "REPLAYED"))))))))))
       (cons 'result (agent-shell-fake-agent--session-options))))
    ("session/set_config_option"
     (let ((option (assoc (map-elt params 'configId) agent-shell-fake-agent--options)))
       (setcdr (cdr option) (list (map-elt params 'value) (nth 2 option))))
     (cons 'result (agent-shell-fake-agent--session-options)))
    ;; What agents offering no options answer instead.
    ((or "session/set_model" "session/set_mode")
     '(result))
    ("session/prompt"
     (cond ((equal (map-nested-elt params '(prompt 0 text)) "crash")
            (agent-shell-fake-agent--exit 9 "prompt crash marker\n"))
           ((not (agent-shell-fake-agent--set-p "hold-prompts"))
            '(result . ((stopReason . "end_turn"))))))
    (_
     '(error . ((code . -32601) (message . "No such method"))))))

(defun agent-shell-fake-agent--run ()
  "Answer each message read from standard input until its end."
  (let ((line nil)
        (coding-system-for-write 'utf-8-unix))
    (while (setq line (ignore-errors (read-from-minibuffer "")))
      (write-region (concat line "\n") nil
                    (expand-file-name "requests.jsonl" agent-shell-fake-agent--directory)
                    t 'silent)
      (let* ((message (json-parse-string line :object-type 'alist))
             (method (map-elt message 'method)))
        (when (equal method "test/exit")
          (agent-shell-fake-agent--exit 7 "idle exit marker\n"))
        (when-let* ((id (map-elt message 'id))
                    (answer (agent-shell-fake-agent--answer method (map-elt message 'params))))
          (agent-shell-fake-agent--send
           `((jsonrpc . "2.0") (id . ,id)
             (,(car answer) . ,(or (cdr answer) (make-hash-table))))))))))

(agent-shell-fake-agent--run)

;;; agent-shell-fake-agent.el ends here
