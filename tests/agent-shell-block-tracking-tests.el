;;; agent-shell-block-tracking-tests.el --- Tests for tracked blocks -*- lexical-binding: t; -*-

(eval-when-compile
  (require 'cl-lib))
(require 'ert)
(require 'agent-shell)
(require 'agent-shell-ui)
(require 'agent-shell-sandbox
         (expand-file-name "agent-shell-sandbox.el"
                           (file-name-directory (or load-file-name buffer-file-name))))

;;; Code:

(defmacro agent-shell-block-tracking-tests--counting-searches (count &rest body)
  "Run BODY, setting COUNT to the number of its searches for a block by id.

These pass no value, testing each block's id.  Finding the range of the
block at a position passes its id as the value and stays near it."
  (declare (indent 1))
  `(let ((backward (symbol-function 'text-property-search-backward))
         (forward (symbol-function 'text-property-search-forward)))
     (setq ,count 0)
     (cl-letf (((symbol-function 'text-property-search-backward)
                (lambda (property &optional value &rest args)
                  (when (and (eq property 'agent-shell-ui-state) (not value))
                    (setq ,count (1+ ,count)))
                  (apply backward property value args)))
               ((symbol-function 'text-property-search-forward)
                (lambda (property &optional value &rest args)
                  (when (and (eq property 'agent-shell-ui-state) (not value))
                    (setq ,count (1+ ,count)))
                  (apply forward property value args))))
       ,@body)))

(cl-defun agent-shell-block-tracking-tests--update (namespace-id block-id &rest model &key append &allow-other-keys)
  "Update or insert fragment BLOCK-ID of NAMESPACE-ID from MODEL.
With APPEND, append its body."
  (let ((inhibit-read-only t))
    (agent-shell-ui-update-fragment
     (apply #'agent-shell-ui-make-fragment-model
            :namespace-id namespace-id :block-id block-id
            (map-delete (copy-sequence model) :append))
     :append append :navigation 'auto :no-undo t)))

(defun agent-shell-block-tracking-tests--render-session ()
  "Render the blocks of a two turn session in the current buffer."
  (let ((inhibit-read-only t))
    (agent-shell-ui-update-text
     :namespace-id "1" :block-id "user" :text "Fix it" :no-undo t)
    (agent-shell-ui-update-text
     :namespace-id "1" :block-id "user" :text " please" :append t :no-undo t)
    ;; More tool calls than `agent-shell-ui--block-cache' holds, grouped.
    (dotimes (i 12)
      (agent-shell-block-tracking-tests--update
       "1" (format "tool%d" i)
       :label-left "[pending]" :label-right (format "Edit f%d.el" i)
       :body (format "diff %d" i) :group-id "activity" :group-label "Tools"))
    ;; An early block, out of the cache, gets its status and more body.
    (agent-shell-block-tracking-tests--update "1" "tool0" :label-left "[completed]")
    (agent-shell-block-tracking-tests--update "1" "tool0" :body "\nmore" :append t)
    ;; A dialog never drawn is deleted, then one is drawn and deleted.
    (agent-shell-ui-delete-fragment
     :namespace-id "1" :block-id "permission-tool3" :no-undo t)
    (agent-shell-block-tracking-tests--update
     "1" "permission-tool4" :label-left "Allow?" :body "Edit f4.el")
    (agent-shell-ui-delete-fragment
     :namespace-id "1" :block-id "permission-tool4" :no-undo t)
    ;; A reply, then a second turn using the same group name.
    (agent-shell-block-tracking-tests--update "1" "reply" :body "Done.")
    (agent-shell-ui-update-text
     :namespace-id "2" :block-id "user" :text "Thanks" :no-undo t)
    (agent-shell-block-tracking-tests--update
     "2" "tool0" :label-left "[pending]" :body "read"
     :group-id "activity" :group-label "Tools")
    (agent-shell-block-tracking-tests--update "1" "tool11" :body "\nlate" :append t)))

(defun agent-shell-block-tracking-tests--count-blocks (qualified-id)
  "Return how many separate blocks QUALIFIED-ID has in the current buffer."
  (let ((count 0)
        (position (point-min))
        (inside nil))
    (while (< position (point-max))
      (let ((here (equal qualified-id
                         (map-elt (get-text-property position 'agent-shell-ui-state)
                                  :qualified-id))))
        (when (and here (not inside))
          (setq count (1+ count)))
        (setq inside here
              position (next-single-property-change
                        position 'agent-shell-ui-state nil (point-max)))))
    count))

(defun agent-shell-block-tracking-tests--update-copied-blocks ()
  "Update and delete blocks of a session copied into the current buffer."
  (agent-shell-block-tracking-tests--update "1" "tool3" :body "\ncopied" :append t)
  (should (= (agent-shell-block-tracking-tests--count-blocks "1-tool3") 1))
  (should (string-match-p "diff 3\ncopied" (buffer-string)))
  (agent-shell-ui-delete-fragment :namespace-id "1" :block-id "reply" :no-undo t)
  (should (= (agent-shell-block-tracking-tests--count-blocks "1-reply") 0))
  (should-not (agent-shell-ui--group-header-range "2-missing"))
  (should (agent-shell-ui--group-header-range "2-activity")))

(ert-deftest agent-shell-block-tracking-renders-alike-test ()
  "A buffer tracking its blocks renders a session as any other does."
  (let ((tracked (with-temp-buffer
                   (agent-shell-ui-track-blocks)
                   (agent-shell-block-tracking-tests--render-session)
                   (buffer-string)))
        (searched (with-temp-buffer
                    (agent-shell-block-tracking-tests--render-session)
                    (buffer-string))))
    (should (equal-including-properties tracked searched))
    (with-temp-buffer
      (insert tracked)
      (dolist (qualified-id '("1-user" "1-activity" "1-tool0" "1-tool11"
                              "1-reply" "2-user" "2-activity" "2-tool0"))
        (should (equal (list qualified-id 1)
                       (list qualified-id
                             (agent-shell-block-tracking-tests--count-blocks qualified-id)))))
      (should (= (agent-shell-block-tracking-tests--count-blocks "1-permission-tool4") 0))
      (should (string-match-p "diff 0\nmore" (buffer-string)))
      (should (string-match-p "diff 11\nlate" (buffer-string))))))

(ert-deftest agent-shell-block-tracking-new-blocks-do-not-search-test ()
  "Inserting new blocks and deleting ones never drawn search for nothing."
  (let ((searches nil))
    (with-temp-buffer
      (agent-shell-ui-track-blocks)
      (agent-shell-block-tracking-tests--counting-searches searches
        (dotimes (i 30)
          (agent-shell-block-tracking-tests--update
           "1" (format "message%d" i) :body (format "text %d" i))
          (agent-shell-ui-delete-fragment
           :namespace-id "1" :block-id (format "permission%d" i) :no-undo t))
        (agent-shell-ui-update-text
         :namespace-id "1" :block-id "user" :text "hi" :no-undo t)
        (should-not (agent-shell-ui--group-header-range "1-activity")))
      (should (= searches 0))
      ;; A known block out of the cache is still searched for.
      (agent-shell-block-tracking-tests--counting-searches searches
        (agent-shell-block-tracking-tests--update "1" "message0" :body " again" :append t))
      (should (> searches 0))
      (should (= (agent-shell-block-tracking-tests--count-blocks "1-message0") 1)))
    (with-temp-buffer
      (agent-shell-block-tracking-tests--counting-searches searches
        (dotimes (i 30)
          (agent-shell-block-tracking-tests--update
           "1" (format "message%d" i) :body (format "text %d" i))))
      (should (>= searches 30)))))

(ert-deftest agent-shell-block-tracking-finds-copied-blocks-test ()
  "Blocks a buffer holds without having inserted them are still found.

Untracked, as in a viewport, and tracked from after they were copied."
  (let ((session (with-temp-buffer
                   (agent-shell-block-tracking-tests--render-session)
                   (buffer-string))))
    (with-temp-buffer
      (insert session)
      (should-not agent-shell-ui--known-blocks)
      (agent-shell-block-tracking-tests--update-copied-blocks))
    (with-temp-buffer
      (insert session)
      (agent-shell-ui-track-blocks)
      (should-not (agent-shell-ui--block-absent-p "2-activity"))
      (should (agent-shell-ui--block-absent-p "1-permission-tool4"))
      (agent-shell-block-tracking-tests--update-copied-blocks))))

(ert-deftest agent-shell-block-tracking-shell-tracks-its-blocks-test ()
  "A shell tracks its blocks from its first one, and updates that in place."
  (agent-shell-sandbox directory
    (cl-letf (;; The handler's first step draws the "Starting agent" block.
              ((symbol-function 'agent-shell--handle)
               (cl-function (lambda (&key shell-buffer &allow-other-keys)
                              (with-current-buffer shell-buffer
                                (agent-shell--initialize-client))))))
      (with-current-buffer (agent-shell--start :config (agent-shell-sandbox-config)
                                               :cwd directory :session-strategy 'new
                                               :new-session t :no-focus t)
        (should-not (agent-shell-ui--block-absent-p "bootstrapping-starting"))
        (should (agent-shell-ui--block-absent-p "bootstrapping-other"))
        (agent-shell--update-bootstrapping-fragment
         :state (agent-shell--state) :block-id "starting"
         :body "\n\nSubscribing..." :append t)
        (should (= (agent-shell-block-tracking-tests--count-blocks "bootstrapping-starting") 1))
        (should (string-match-p "Creating client\\.\\.\\.\n\nSubscribing\\.\\.\\."
                                (buffer-string)))))))

(provide 'agent-shell-block-tracking-tests)

;;; agent-shell-block-tracking-tests.el ends here
