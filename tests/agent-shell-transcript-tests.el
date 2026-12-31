;;; agent-shell-transcript-tests.el --- Tests for transcript files -*- lexical-binding: t; -*-

(eval-when-compile
  (require 'cl-lib))
(require 'ert)
(require 'agent-shell)
(require 'agent-shell-sandbox
         (expand-file-name "agent-shell-sandbox.el"
                           (file-name-directory (or load-file-name buffer-file-name))))

;;; Code:

(defun agent-shell-transcript-tests--start (directory)
  "Start a shell in DIRECTORY, whose agent is never asked anything.  Return it."
  (cl-letf (((symbol-function 'agent-shell--handle) #'ignore))
    (agent-shell--start :config (agent-shell-sandbox-config)
                        :cwd directory :session-strategy 'new
                        :new-session t :no-focus t)))

(defun agent-shell-transcript-tests--append (&rest texts)
  "Append each of TEXTS to the current shell's transcript."
  (dolist (text texts)
    (agent-shell--append-transcript :text text :file-path agent-shell--transcript-file)))

(defun agent-shell-transcript-tests--body (file)
  "Return what FILE holds after its title, or nil when there is no FILE."
  (when (file-exists-p file)
    (with-temp-buffer
      (insert-file-contents file)
      (search-forward "# Agent Shell Transcript\n\n")
      (buffer-substring-no-properties (point) (point-max)))))

(ert-deftest agent-shell-transcript-written-at-once-by-default-test ()
  "Without a delay, each text is in the file when appending returns."
  (agent-shell-sandbox directory
    (with-current-buffer (agent-shell-transcript-tests--start directory)
      (let ((agent-shell-transcript-write-delay nil))
        (agent-shell-transcript-tests--append "one ")
        (should (equal (agent-shell-transcript-tests--body agent-shell--transcript-file)
                       "one "))
        (should-not agent-shell--transcript-write-timer)))))

(ert-deftest agent-shell-transcript-write-delay-gathers-text-test ()
  "With a delay, texts are written together, in order, once it elapsed."
  (agent-shell-sandbox directory
    (with-current-buffer (agent-shell-transcript-tests--start directory)
      (let ((agent-shell-transcript-write-delay 0.05)
            (file agent-shell--transcript-file)
            (write (symbol-function 'write-region))
            (writes 0))
        (cl-letf (((symbol-function 'write-region)
                   (lambda (start end filename &optional append &rest args)
                     (when append
                       (setq writes (1+ writes)))
                     (apply write start end filename append args))))
          (agent-shell-transcript-tests--append "one " "two " "three ")
          (should-not (file-exists-p file))
          (agent-shell-sandbox-wait-until (lambda () (> writes 0)))
          (should (equal (agent-shell-transcript-tests--body file) "one two three "))
          (should (= writes 1))
          ;; The next text gets a timer of its own.
          (agent-shell-transcript-tests--append "four")
          (agent-shell-sandbox-wait-until (lambda () (> writes 1)))
          (should (equal (agent-shell-transcript-tests--body file)
                         "one two three four")))))))

(ert-deftest agent-shell-transcript-queue-written-before-leaving-test ()
  "Text still queued is written when its shell is killed or Emacs exits."
  (agent-shell-sandbox directory
    (let* ((agent-shell-transcript-write-delay 1000)
           (shell (agent-shell-transcript-tests--start directory))
           (file (buffer-local-value 'agent-shell--transcript-file shell)))
      (should (memq #'agent-shell--write-queued-transcripts kill-emacs-hook))
      (with-current-buffer shell
        (agent-shell-transcript-tests--append "one "))
      (agent-shell--write-queued-transcripts)
      (should (equal (agent-shell-transcript-tests--body file) "one "))
      (with-current-buffer shell
        (agent-shell-transcript-tests--append "two"))
      (kill-buffer shell)
      (should (equal (agent-shell-transcript-tests--body file) "one two")))))

(ert-deftest agent-shell-transcript-queue-written-before-reading-test ()
  "A fork copies its source's transcript with the text still queued."
  (agent-shell-sandbox directory
    (let* ((agent-shell-transcript-write-delay 1000)
           (source (agent-shell-transcript-tests--start directory))
           (fork (agent-shell-transcript-tests--start directory)))
      (with-current-buffer source
        (map-put! agent-shell--state :session (list (cons :id "abc")))
        (setq-local agent-shell--transcript-file
                    (expand-file-name "source.md" (file-name-directory
                                                   agent-shell--transcript-file)))
        (agent-shell-transcript-tests--append "hello"))
      (with-current-buffer fork
        (agent-shell--fork-transcript "abc")
        (should (equal (agent-shell-transcript-tests--body agent-shell--transcript-file)
                       "hello"))))))

(ert-deftest agent-shell-transcript-failed-write-disables-it-test ()
  "A write that fails later disables the transcript with one message."
  (agent-shell-sandbox directory
    (with-current-buffer (agent-shell-transcript-tests--start directory)
      (let ((agent-shell-transcript-write-delay 1000)
            (messages nil))
        (agent-shell-transcript-tests--append "one ")
        (cl-letf (((symbol-function 'write-region)
                   (lambda (&rest _) (signal 'file-error '("Disk full"))))
                  ((symbol-function 'message)
                   (lambda (&rest args) (push (apply #'format-message args) messages))))
          (agent-shell--write-queued-transcript)
          (agent-shell--write-queued-transcript))
        (should-not agent-shell--transcript-file)
        (should (= (length messages) 1))
        (should (string-prefix-p "Transcript disabled:" (seq-first messages)))))))

(ert-deftest agent-shell-transcript-in-writable-project-test ()
  "A project that can hold .agent-shell/ keeps its transcripts there."
  (agent-shell-sandbox directory
    (let ((path (agent-shell--default-transcript-file-path)))
      (should (equal (file-name-directory path)
                     (expand-file-name ".agent-shell/transcripts/" directory)))
      (should (file-directory-p (file-name-directory path))))))

(ert-deftest agent-shell-transcript-outside-unwritable-project-test ()
  "A project that can't hold .agent-shell/ gets a global transcript.
Its shell is then killed without a question."
  (agent-shell-sandbox directory
    (let* ((project (file-name-as-directory (expand-file-name "my project" directory)))
           (expected (expand-file-name
                      (concat "agent-shell/transcripts/"
                              (replace-regexp-in-string
                               "[^[:alnum:]]" "-" (directory-file-name project))
                              "/")
                      directory)))
      (make-directory project)
      ;; Creating the directory really fails when a file has its name.
      (write-region "" nil (expand-file-name ".agent-shell" project) nil 'silent)
      (let ((shell (agent-shell-transcript-tests--start project)))
        (with-current-buffer shell
          (should (equal (file-name-directory agent-shell--transcript-file) expected))
          (should (file-directory-p expected))
          (should (local-variable-p 'shell-maker-prompt-before-killing-buffer))
          (should-not shell-maker-prompt-before-killing-buffer)
          ;; Starting text leaves every shell modified, which is what
          ;; makes shell-maker ask.
          (set-buffer-modified-p t))
        (should (kill-buffer shell))
        (should-not (buffer-live-p shell))))))

(provide 'agent-shell-transcript-tests)

;;; agent-shell-transcript-tests.el ends here
