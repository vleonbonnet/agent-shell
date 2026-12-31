;;; agent-shell-viewport-org-tests.el --- Tests for composing in Org syntax -*- lexical-binding: t; -*-

(eval-when-compile
  (require 'cl-lib))
(require 'ert)
(require 'org)
(require 'org-element)
(require 'agent-shell)
(require 'agent-shell-viewport)

;;; Code:

(defmacro agent-shell-viewport-org-tests--compose (org &rest body)
  "Run BODY in a compose buffer, in Org syntax when ORG is non-nil."
  (declare (indent 1))
  `(unwind-protect
       (with-temp-buffer
         (cl-letf (((symbol-function 'agent-shell-viewport--update-header) #'ignore)
                   ((symbol-function 'agent-shell-viewport--clean-up) #'ignore))
           (let ((agent-shell-viewport-compose-in-org-syntax ,org))
             (agent-shell-viewport-edit-mode))
           ,@body))
     (agent-shell-viewport--set-org-parent nil)))

(ert-deftest agent-shell-viewport-compose-in-org-syntax-test ()
  "A compose buffer in Org syntax has Org's faces, keys and commands."
  (agent-shell-viewport-org-tests--compose t
    (should (derived-mode-p 'org-mode))
    (should (derived-mode-p 'text-mode))
    (insert "* Fix it\n\n#+begin_src elisp\n  (foo)\n#+end_src\n")
    (font-lock-ensure)
    (goto-char (point-min))
    (should (memq 'org-level-1 (ensure-list (get-text-property (+ 2 (point)) 'face))))
    (should (equal (org-element-property :raw-value (org-element-at-point)) "Fix it"))
    (search-forward "(foo)")
    (should (eq (org-element-type (org-element-at-point)) 'src-block))
    ;; The compose keys come first, Org's fill the rest.
    (should (eq (key-binding (kbd "C-c C-c"))
                (lookup-key agent-shell-viewport-edit-mode-map (kbd "C-c C-c"))))
    (should (eq (key-binding (kbd "C-c C-,")) #'org-insert-structure-template))))

(ert-deftest agent-shell-viewport-compose-as-text-by-default-test ()
  "A compose buffer is plain text by default, also after one that wasn't."
  (should-not (default-value 'agent-shell-viewport-compose-in-org-syntax))
  (agent-shell-viewport-org-tests--compose t
    (should (derived-mode-p 'org-mode))
    (agent-shell-viewport-org-tests--compose nil
      (should-not (derived-mode-p 'org-mode))
      (should (derived-mode-p 'text-mode))
      (should (eq (current-local-map) agent-shell-viewport-edit-mode-map)))))

(provide 'agent-shell-viewport-org-tests)

;;; agent-shell-viewport-org-tests.el ends here
