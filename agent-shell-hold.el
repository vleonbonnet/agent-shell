;;; agent-shell-hold.el --- Hold shells back from starting their agent -*- lexical-binding: t; -*-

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
;; A shell may be created when its agent had better not start yet, such
;; as while a package manager replaces the agent's program.  With
;; `agent-shell-hold-function' set, the shell waits, saying for what,
;; until `agent-shell-release-held-shells' finds it can go on, or until
;; `agent-shell-hold-timeout'.

;;; Code:

(eval-when-compile
  (require 'cl-lib))
(require 'map)
(require 'seq)

(declare-function agent-shell--update-bootstrapping-fragment "agent-shell")
(declare-function agent-shell-buffers "agent-shell")
(defvar agent-shell--state)

(defcustom agent-shell-hold-function nil
  "Function telling whether a shell must wait before it starts its agent.

Called in the shell's buffer with the command about to run, as a list
of strings.  Return nil to start it, or a string naming what the shell
waits for.  When that is over, call `agent-shell-release-held-shells'.

For example, to wait while `my-updating-p' says a program is updated:

  (setq agent-shell-hold-function
        (lambda (command)
          (when (my-updating-p (car command))
            (format \"the update of %s\" (car command)))))"
  :type '(choice (const :tag "Never wait" nil)
                 function)
  :group 'agent-shell)

(defcustom agent-shell-hold-timeout 300
  "Seconds after which a held shell starts its agent anyway."
  :type 'natnum
  :group 'agent-shell)

(cl-defun agent-shell-hold--reason (&key client)
  "Return what the current shell must wait for to start CLIENT, or nil."
  (when agent-shell-hold-function
    (funcall agent-shell-hold-function
             (cons (map-elt client :command)
                   (map-elt client :command-params)))))

(cl-defun agent-shell-hold--start (&key shell-buffer start)
  "Call START, which starts SHELL-BUFFER's agent, once nothing holds it."
  (with-current-buffer shell-buffer
    (if-let* ((reason (agent-shell-hold--reason
                       :client (map-elt agent-shell--state :client))))
        (progn
          (agent-shell--update-bootstrapping-fragment
           :state agent-shell--state
           :block-id "starting"
           :body (format "\n\nWaiting for %s..." reason)
           :append t)
          (agent-shell-hold--cancel)
          (map-put! agent-shell--state :hold
                    (list (cons :reason reason)
                          (cons :start start)
                          (cons :timer (run-at-time agent-shell-hold-timeout nil
                                                    #'agent-shell-hold--release
                                                    shell-buffer t)))))
      (funcall start))))

(defun agent-shell-hold--cancel ()
  "Forget the current shell's hold, if any, and return it."
  (when-let* ((hold (map-elt agent-shell--state :hold)))
    (cancel-timer (map-elt hold :timer))
    (map-put! agent-shell--state :hold nil)
    hold))

(defun agent-shell-hold--release (shell-buffer &optional timed-out)
  "Start SHELL-BUFFER's agent if it's still held, saying so if TIMED-OUT."
  (when (buffer-live-p shell-buffer)
    (with-current-buffer shell-buffer
      (when-let* ((hold (agent-shell-hold--cancel)))
        (when timed-out
          (agent-shell--update-bootstrapping-fragment
           :state agent-shell--state
           :block-id "starting"
           :body (format "\n\nStill waiting for %s after %d s; starting anyway..."
                         (map-elt hold :reason) agent-shell-hold-timeout)
           :append t))
        (funcall (map-elt hold :start))))))

(defun agent-shell-release-held-shells ()
  "Start the agent of each shell `agent-shell-hold-function' no longer holds.

Each starts from a timer of its own, so this is safe to call from a hook."
  (seq-do (lambda (shell-buffer)
            (with-current-buffer shell-buffer
              (when (and (map-elt agent-shell--state :hold)
                         (not (agent-shell-hold--reason
                               :client (map-elt agent-shell--state :client))))
                (run-at-time 0 nil #'agent-shell-hold--release shell-buffer))))
          (agent-shell-buffers)))

(provide 'agent-shell-hold)

;;; agent-shell-hold.el ends here
