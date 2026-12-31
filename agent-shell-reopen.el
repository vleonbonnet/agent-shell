;;; agent-shell-reopen.el --- Restore shells with the desktop -*- lexical-binding: t; -*-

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
;; `agent-shell-reopen-mode' makes `desktop-save-mode' restore shells.
;; The desktop file keeps each shell's agent, directory and session, and
;; the agent replays the conversation when the shell is restored.
;;
;; A shell that can't be restored, because its directory is gone for
;; example, leaves a placeholder in its windows.  It holds the shell's
;; entry for the next save, and `g' there tries again.
;;
;; This file loads without the rest of agent-shell, which a desktop
;; holding no shell doesn't need.

;;; Code:

(eval-when-compile
  (require 'cl-lib))
(require 'desktop)
(require 'map)
(require 'seq)

(declare-function agent-shell--resolve-config-designator "agent-shell")
(declare-function agent-shell--start "agent-shell")
(declare-function agent-shell-chat-mode "agent-shell-chat-mode")
(declare-function agent-shell-get-config "agent-shell")
(declare-function agent-shell-session-id "agent-shell")
(declare-function shell-maker-set-buffer-name "shell-maker")
(defvar agent-shell--state)

(defcustom agent-shell-reopen-hold-function nil
  "Function telling whether a restored shell must wait before it starts.

Called with the agent's identifier, such as `claude-code', and START, a
function of no arguments.  Return nil to start the shell now.  Otherwise
return the text its placeholder shows meanwhile, and call START later:
the shell then starts in the placeholder's windows, unless it was
started with \\`g' or killed by then.

For example, to restore Claude's shells once a password was read:

  (setq agent-shell-reopen-hold-function
        (lambda (agent start)
          (when (and (eq agent \\='claude-code) (not my-password))
            (add-hook \\='my-password-read-hook start)
            \"Starts once the password is read.  Press g to start now.\")))"
  :type '(choice (const :tag "Never wait" nil)
                 function)
  :group 'agent-shell)

(defvar agent-shell-reopen--restoring nil
  "Entry of the shell being restored, while it is created.")

(defvar-local agent-shell-reopen--entry nil
  "Desktop entry a restored shell or a placeholder comes from.

As saved in the desktop file, for example:

  (:agent claude-code
   :directory \"/path/to/project/\"
   :session-id \"4526d669-3d57-4e2c-a739-9dc0b82f1775\")")

(define-derived-mode agent-shell-reopen-pending-mode special-mode "Agent restore"
  "Major mode of the placeholder of a shell not restored yet.

\\{agent-shell-reopen-pending-mode-map}"
  :interactive nil)

(keymap-set agent-shell-reopen-pending-mode-map "g" #'agent-shell-reopen-retry)

;;;###autoload
(define-minor-mode agent-shell-reopen-mode
  "Save shells in the desktop, and restore them with it.

A shell without a session isn't saved: it would start a new one."
  :global t
  :group 'agent-shell
  (seq-do (lambda (mode)
            (setf (alist-get mode desktop-buffer-mode-handlers nil t)
                  (and agent-shell-reopen-mode #'agent-shell-reopen-buffer)))
          '(agent-shell-mode agent-shell-reopen-pending-mode))
  (setf (alist-get 'agent-shell-chat-mode desktop-minor-mode-handlers nil t)
        (and agent-shell-reopen-mode #'agent-shell-reopen--restore-chat-mode))
  (cond
   (agent-shell-reopen-mode
    (advice-add 'desktop-save-buffer-p :before-while #'agent-shell-reopen--worth-saving-p)
    (add-hook 'agent-shell-mode-hook #'agent-shell-reopen--enable-saving))
   (t
    (advice-remove 'desktop-save-buffer-p #'agent-shell-reopen--worth-saving-p)
    (remove-hook 'agent-shell-mode-hook #'agent-shell-reopen--enable-saving)))
  (seq-do (lambda (buffer)
            (with-current-buffer buffer
              (when (derived-mode-p 'agent-shell-mode)
                (if agent-shell-reopen-mode
                    (agent-shell-reopen--enable-saving)
                  (kill-local-variable 'desktop-save-buffer)))))
          (buffer-list)))

;;; Saving

(defun agent-shell-reopen--enable-saving ()
  "Include the current shell in desktop saves."
  (setq-local desktop-save-buffer #'agent-shell-reopen--save)
  (when agent-shell-reopen--restoring
    (setq agent-shell-reopen--entry (copy-tree agent-shell-reopen--restoring))))

(defun agent-shell-reopen--save (_dirname)
  "Return the desktop entry of the current shell or placeholder.

A shell connecting to its session, or that failed to, keeps its ID."
  (if (and (derived-mode-p 'agent-shell-mode)
           (bound-and-true-p agent-shell--state))
      (list :agent (map-elt (agent-shell-get-config (current-buffer)) :identifier)
            :directory default-directory
            :session-id (or (map-nested-elt agent-shell--state '(:session :id))
                            (map-elt agent-shell--state :resume-session-id)
                            (plist-get agent-shell-reopen--entry :session-id)))
    agent-shell-reopen--entry))

(defun agent-shell-reopen--worth-saving-p (_filename buffer-name mode &rest _)
  "Return nil if BUFFER-NAME, in major MODE, is a shell without a session.

Advises `desktop-save-buffer-p', which decides on the others."
  (or (not (or (provided-mode-derived-p mode 'agent-shell-mode)
               (provided-mode-derived-p mode 'agent-shell-reopen-pending-mode)))
      (with-current-buffer buffer-name
        (and (plist-get (agent-shell-reopen--save nil) :session-id) t))))

;;; Restoring

;;;###autoload
(defun agent-shell-reopen-buffer (_file-name name entry)
  "Restore the shell NAME of desktop ENTRY without selecting it.

Intended for `desktop-buffer-mode-handlers'.  Return the shell, or its
placeholder.  If a live shell already runs the session, whatever its
name, return that one: two agents would write to one conversation."
  (or (agent-shell-reopen--running-shell :entry entry)
      (agent-shell-reopen--hold :name name :entry entry)
      (agent-shell-reopen--start :name name :entry entry)))

(cl-defun agent-shell-reopen--running-shell (&key entry except)
  "Return a live shell on ENTRY's agent and session, other than EXCEPT."
  (when-let* ((session-id (plist-get entry :session-id)))
    (seq-find (lambda (buffer)
                (and (not (eq buffer except))
                     (process-live-p (get-buffer-process buffer))
                     (with-current-buffer buffer
                       (and (derived-mode-p 'agent-shell-mode)
                            (let ((running (agent-shell-reopen--save nil)))
                              (and (equal (plist-get running :agent) (plist-get entry :agent))
                                   (equal (plist-get running :session-id) session-id)))))))
              (buffer-list))))

(cl-defun agent-shell-reopen--hold (&key name entry)
  "Return a placeholder NAME for ENTRY if its shell must wait, else nil."
  (when agent-shell-reopen-hold-function
    (let ((placeholder nil))
      (when-let* ((text (funcall agent-shell-reopen-hold-function
                                 (plist-get entry :agent)
                                 (lambda ()
                                   (when (buffer-live-p placeholder)
                                     (with-current-buffer placeholder
                                       (agent-shell-reopen-retry)))))))
        (setq placeholder (agent-shell-reopen--make-placeholder
                           :name name :entry entry :text text))))))

(cl-defun agent-shell-reopen--start (&key name entry)
  "Start the shell NAME of ENTRY, or return a placeholder saying why it can't."
  (condition-case err
      (let ((directory (plist-get entry :directory)))
        (unless (and (stringp directory) (file-directory-p directory))
          (error "Not an existing directory: %s" directory))
        (require 'agent-shell)
        (let* ((config (or (agent-shell--resolve-config-designator (plist-get entry :agent))
                           (error "Unknown agent: %s" (plist-get entry :agent))))
               (agent-shell-reopen--restoring entry)
               ;; Unsafe directory variables would ask.
               (enable-local-variables :safe)
               (buffer (agent-shell--start :config config
                                           :cwd directory
                                           :session-id (plist-get entry :session-id)
                                           :session-strategy 'new
                                           :new-session t
                                           :no-focus t)))
          (shell-maker-set-buffer-name buffer name)
          buffer))
    (error
     (agent-shell-reopen--make-placeholder
      :name name
      :entry entry
      :text (format "This shell could not be restored: %s

Press g to try again.  Its session is kept in the desktop until then.
" (error-message-string err))))))

(cl-defun agent-shell-reopen--make-placeholder (&key name entry text)
  "Return a new buffer NAME showing TEXT and standing for the shell of ENTRY."
  (with-current-buffer (generate-new-buffer name)
    (agent-shell-reopen-pending-mode)
    (setq agent-shell-reopen--entry (copy-tree entry))
    (setq-local desktop-save-buffer #'agent-shell-reopen--save)
    (let ((inhibit-read-only t))
      (insert text))
    (current-buffer)))

(defun agent-shell-reopen-retry ()
  "Restore the shell of the current placeholder, or failed shell, in its place.

Starts at once a shell that `agent-shell-reopen-hold-function' holds."
  (interactive)
  (unless (and agent-shell-reopen--entry
               (not (and (derived-mode-p 'agent-shell-mode)
                         (agent-shell-session-id))))
    (user-error "Not a shell the desktop failed to restore"))
  (let ((old-buffer (current-buffer))
        (name (buffer-name))
        (entry (agent-shell-reopen--save nil)))
    ;; Free the name for the shell.
    (rename-buffer (concat name " (retrying)") t)
    (let ((buffer (or (agent-shell-reopen--running-shell :entry entry :except old-buffer)
                      (agent-shell-reopen--start :name name :entry entry))))
      (seq-do (lambda (window)
                (set-window-buffer window buffer))
              (get-buffer-window-list old-buffer nil t))
      (kill-buffer old-buffer))))

(defun agent-shell-reopen--restore-chat-mode (_locals)
  "Turn chat mode on in a restored shell, but not in a placeholder.

The desktop turns saved minor modes on in what its handler returned,
where chat mode's refusal of other buffers would end the whole restore."
  (when (derived-mode-p 'agent-shell-mode)
    (agent-shell-chat-mode 1)))

(provide 'agent-shell-reopen)

;;; agent-shell-reopen.el ends here
