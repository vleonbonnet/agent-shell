;;; agent-shell-connection.el --- Resume a conversation whose agent exited -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Valentin Leon

;; Author: Valentin Leon <valentin@leon.click>
;; URL: https://github.com/vleonbonnet/agent-shell

;; This package is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;; This package is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;;
;; A shell outlives its agent: when the agent's process exits, the shell
;; keeps its conversation, input and queued prompts, and its status is
;; `disconnected'.  The next prompt submitted starts the agent again and
;; resumes the conversation before it is sent.
;;
;; A request in flight when the agent exited is never sent again, as the
;; agent may have acted on it.  A conversation that can't be resumed
;; leaves the shell disconnected for the next prompt to try again, rather
;; than starting another conversation.
;;
;; This also ends the turn, or the start, of a shell whose handler of an
;; agent's response signals an error, as nothing else would.

;;; Code:

(eval-when-compile
  (require 'cl-lib))
(require 'acp)
(require 'map)
(require 'seq)
(require 'shell-maker)
(require 'agent-shell-heartbeat)

(declare-function agent-shell--config-options "agent-shell")
(declare-function agent-shell--current-mode-id "agent-shell")
(declare-function agent-shell--current-model-id "agent-shell")
(declare-function agent-shell--emit-event "agent-shell")
(declare-function agent-shell--finish-output "agent-shell")
(declare-function agent-shell--handle "agent-shell")
(declare-function agent-shell--initiate-session "agent-shell")
(declare-function agent-shell--initiate-session-resume-by-id "agent-shell")
(declare-function agent-shell--make-bootstrap-failure-handler "agent-shell")
(declare-function agent-shell--shutdown "agent-shell")
(declare-function agent-shell--uninhibit-sleep "agent-shell")
(declare-function agent-shell--update-header-and-mode-line "agent-shell")
(defvar agent-shell--state)
(defvar agent-shell-session-restore-verbosity)

(cl-defun agent-shell-connection--subscribe (&key state)
  "Keep STATE's shell aware of what happens to its agent's process."
  (let* ((client (map-elt state :client))
         (shell-buffer (map-elt state :buffer))
         (call-in-shell (lambda (function detail)
                          (when (buffer-live-p shell-buffer)
                            (with-current-buffer shell-buffer
                              (when (eq client (map-elt agent-shell--state :client))
                                (funcall function :detail detail)))))))
    (acp-subscribe-to-disconnects
     :client client
     :on-disconnect (lambda (detail)
                      (funcall call-in-shell #'agent-shell-connection--lose detail)))
    (acp-subscribe-to-handler-errors
     :client client
     :on-handler-error (lambda (detail)
                         (funcall call-in-shell #'agent-shell-connection--end-stalled detail)))))

(cl-defun agent-shell-connection--lose (&key detail keep-turn)
  "Mark the current shell disconnected, for the reason DETAIL.

Ends its turn, unless KEEP-TURN is non-nil: the turn is then the one
about to reconnect it."
  (map-put! agent-shell--state :connection-error detail)
  (map-put! agent-shell--state :connection-since (float-time))
  (map-put! agent-shell--state :connection-retrying nil)
  (map-put! agent-shell--state :init-finished nil)
  (map-put! agent-shell--state :active-requests nil)
  (map-put! agent-shell--state :tool-calls nil)
  (map-put! agent-shell--state :elicitations nil)
  (agent-shell--uninhibit-sleep agent-shell--state)
  (agent-shell-connection--end-turn :detail detail :keep-turn keep-turn)
  (agent-shell--update-header-and-mode-line))

(cl-defun agent-shell-connection--end-turn (&key detail keep-turn)
  "Emit the error DETAIL, then end the current shell's turn if there's one.
Only emit it when KEEP-TURN is non-nil."
  (agent-shell-heartbeat-stop :heartbeat (map-elt agent-shell--state :heartbeat))
  (agent-shell--emit-event :event 'error :data (list (cons :message detail)))
  (when (and (not keep-turn) (shell-maker-busy))
    (agent-shell--finish-output :config shell-maker--config :success nil)))

(cl-defun agent-shell-connection--end-stalled (&key detail)
  "End what the current shell waited for, after a handler's error DETAIL.

That's its reconnection, its start or its turn.  With another request
still in flight, its response carries on with it."
  (cond
   ((map-nested-elt agent-shell--state '(:client :pending-requests)))
   ((map-elt agent-shell--state :connection-retrying)
    (agent-shell-connection--lose :detail detail))
   ((map-elt agent-shell--state :connection-error))
   ((not (map-elt agent-shell--state :init-finished))
    (funcall (agent-shell--make-bootstrap-failure-handler
              :state agent-shell--state
              :shell-buffer (current-buffer)
              :failure "Couldn't start the session")
             `((message . ,detail)) nil))
   ((shell-maker-busy)
    (agent-shell-connection--end-turn :detail detail))))

(cl-defun agent-shell-connection--submit (&key command shell-buffer)
  "Handle COMMAND, just submitted in SHELL-BUFFER, reconnecting it if needed."
  (with-current-buffer shell-buffer
    (condition-case err
        (progn
          (agent-shell-connection--prepare-retry)
          (agent-shell--handle :command command :shell-buffer shell-buffer))
      (error
       (cond
        ((map-elt agent-shell--state :connection-error)
         (agent-shell-connection--lose :detail (error-message-string err)))
        (t
         ;; The shell would stay busy with a turn nothing ends.
         (unless (map-elt agent-shell--state :active-requests)
           (agent-shell-connection--end-turn :detail (error-message-string err)))
         (signal (car err) (cdr err))))))))

(defun agent-shell-connection--prepare-retry ()
  "Reset the current shell for `agent-shell--handle' to connect it again.

Does nothing unless its agent exited.  The model, mode and options in use
are set again once connected, as the agent starts with its defaults."
  (let* ((state agent-shell--state)
         (process (map-nested-elt state '(:client :process))))
    ;; Its exit may not have been reported yet.
    (when (and process
               (not (process-live-p process))
               (not (map-elt state :connection-error)))
      (agent-shell-connection--lose
       :detail "Adapter disconnected before the next prompt" :keep-turn t))
    (when (and (map-elt state :connection-error)
               (not (map-elt state :connection-retrying)))
      (let ((session-id (or (map-nested-elt state '(:session :id))
                            (map-elt state :resume-session-id)))
            (config (copy-tree (map-elt state :agent-config)))
            (model-id (agent-shell--current-model-id state))
            (mode-id (agent-shell--current-mode-id state))
            (options (seq-map (lambda (option)
                                (cons (map-elt option :id) (map-elt option :current-value)))
                              (agent-shell--config-options state))))
        (unless session-id
          (user-error "The disconnected agent has no conversation to resume"))
        ;; Kept from the first try, as a failed one leaves its own.
        (unless (map-elt state :connection-config)
          (map-put! state :connection-config (map-elt state :agent-config))
          (setf (alist-get :default-model-id config) (lambda () model-id)
                (alist-get :default-session-mode-id config) (lambda () mode-id)
                (alist-get :default-config-options config) (lambda () options)))
        (agent-shell--shutdown)
        (map-put! state :agent-config config)
        (map-put! state :resume-session-id session-id)
        (map-put! state :fork-session-id nil)
        (setf (map-elt (map-elt state :session) :id) nil)
        (map-put! state :pending-restore nil)
        (map-put! state :connection-retrying t)))))

(cl-defun agent-shell-connection--initiate-session (&key shell-buffer on-session-init)
  "Resume SHELL-BUFFER's conversation if reconnecting it, else start its session.
Call ON-SESSION-INIT once there's a session."
  (let* ((state agent-shell--state)
         (client (map-elt state :client))
         (fail (lambda ()
                 (when (eq client (map-elt state :client))
                   (with-current-buffer shell-buffer
                     (agent-shell-connection--lose
                      :detail "Couldn't resume the conversation.  Submit again to retry"))))))
    (cond
     ((not (map-elt state :connection-retrying))
      (agent-shell--initiate-session :shell-buffer shell-buffer
                                     :on-session-init on-session-init))
     ((or (map-elt state :supports-session-load)
          (map-elt state :supports-session-resume))
      ;; Loading replays the conversation the shell already shows, which
      ;; `agent-shell--append-restore-notification' then drops.
      (let ((agent-shell-session-restore-verbosity
             (if (map-elt state :supports-session-resume) 'minimal 'full)))
        (agent-shell--initiate-session-resume-by-id
         :session-id (map-elt state :resume-session-id)
         :on-session-init on-session-init
         :on-failure fail)))
     (t
      (funcall fail)))))

(defun agent-shell-connection--note-ready ()
  "Forget the current shell's lost connection, now that it is ready again."
  (when (map-elt agent-shell--state :connection-retrying)
    (map-put! agent-shell--state :agent-config
              (map-elt agent-shell--state :connection-config))
    (seq-do (lambda (key) (map-put! agent-shell--state key nil))
            '(:connection-error :connection-since :connection-retrying :connection-config))))

(provide 'agent-shell-connection)

;;; agent-shell-connection.el ends here
