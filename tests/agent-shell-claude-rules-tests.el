;;; agent-shell-claude-rules-tests.el --- Tests for permissions by Claude's rules -*- lexical-binding: t; -*-

(eval-when-compile
  (require 'cl-lib))
(require 'ert)
(require 'agent-shell)
(require 'agent-shell-claude-rules)

;;; Code:

(defmacro agent-shell-claude-rules-tests--with-home (home project &rest body)
  "Run BODY with HOME and PROJECT bound to new directories, holding no settings."
  (declare (indent 2))
  `(let* ((,home (file-name-as-directory
                  (file-truename (make-temp-file "agent-shell-claude-home" t))))
          (,project (file-name-as-directory (expand-file-name "src/project" ,home)))
          (process-environment (append (list (concat "HOME=" (directory-file-name ,home))
                                             "CLAUDE_CONFIG_DIR")
                                       process-environment))
          (agent-shell-cwd-function nil)
          (default-directory ,project)
          (inhibit-message t))
     (make-directory ,project t)
     (unwind-protect
         (cl-letf (((symbol-function 'agent-shell-cwd) (lambda () ,project)))
           ,@body)
       (delete-directory ,home t))))

(cl-defun agent-shell-claude-rules-tests--write (file &key ask deny)
  "Write settings FILE with the rules ASK and DENY."
  (make-directory (file-name-directory file) t)
  (with-temp-file file
    (insert (json-serialize `((permissions . ((ask . ,(vconcat ask))
                                              (deny . ,(vconcat deny)))))))))

(defun agent-shell-claude-rules-tests--answer (tool-call)
  "Return how a request for TOOL-CALL is answered: \"allow\", \"deny\" or `ask'."
  (let* ((answer nil)
         (handled (agent-shell-claude-rules-respond
                   `((:tool-call . ,tool-call)
                     (:options . (((:kind . "allow_always") (:option-id . "always"))
                                  ((:kind . "allow_once") (:option-id . "allow"))
                                  ((:kind . "reject_once") (:option-id . "deny"))))
                     (:respond . ,(lambda (option-id) (setq answer option-id)))))))
    (should (eq (and handled t) (and answer t)))
    (or answer 'ask)))

(defun agent-shell-claude-rules-tests--match (rule tool-call)
  "Return how RULE, a string from a file in ~/.claude, matches TOOL-CALL."
  (agent-shell-claude-rules--match
   :rule (list (cons :rule rule) (cons :directory (expand-file-name "~/.claude/")))
   :tool-call tool-call))

(ert-deftest agent-shell-claude-rules-ask-deny-allow-test ()
  "Deny rules come first, then ask rules, and the rest is allowed."
  (agent-shell-claude-rules-tests--with-home home project
    (agent-shell-claude-rules-tests--write
     (expand-file-name ".claude/settings.json" home)
     :ask '("Bash(ask *)" "Bash(both *)" "mcp__chat__send") :deny '("Bash(deny *)" "Bash(both *)"))
    (pcase-dolist (`(,command ,answer) '(("other x" "allow") ("ask x" ask)
                                         ("deny x" "deny") ("both x" "deny")))
      (should (equal (list command answer)
                     (list command (agent-shell-claude-rules-tests--answer
                                    `((:kind . "execute") (:tool-name . "Bash")
                                      (:raw-input . ((command . ,command)))))))))
    (should (eq (agent-shell-claude-rules-tests--answer
                 '((:kind . "other") (:tool-name . "mcp__chat__send")))
                'ask))
    (should (equal (agent-shell-claude-rules-tests--answer
                    '((:kind . "other") (:tool-name . "mcp__chat__read")))
                   "allow"))))

(ert-deftest agent-shell-claude-rules-plans-are-asked-test ()
  "Plans and changes of mode are never answered."
  (agent-shell-claude-rules-tests--with-home home project
    (dolist (tool-call '(((:kind . "switch_mode") (:title . "Approve Plan"))
                         ((:kind . "switch_mode") (:title . "EnterPlanMode"))
                         ((:kind . "other") (:raw-input . ((plan . "Proposed changes"))))
                         ((:kind . "other") (:raw-input . ((plan . ""))))))
      (should (eq (agent-shell-claude-rules-tests--answer tool-call) 'ask)))))

(ert-deftest agent-shell-claude-rules-files-test ()
  "Rules come from the user's, the organization's and the project's settings."
  (agent-shell-claude-rules-tests--with-home home project
    (let ((call (lambda (command)
                  (agent-shell-claude-rules-tests--answer
                   `((:kind . "execute") (:command . ,command))))))
      (should (equal (funcall call "aws s3 ls") "allow"))
      (pcase-dolist (`(,file ,command)
                     `((,(expand-file-name ".claude/settings.json" home) "user")
                       (,(expand-file-name ".claude/remote-settings.json" home) "remote")
                       (,(expand-file-name ".claude/settings.json" project) "shared")
                       (,(expand-file-name ".claude/settings.local.json" project) "local")))
        (agent-shell-claude-rules-tests--write file :ask (list (format "Bash(%s *)" command)))
        (should (eq (funcall call (concat command " x")) 'ask)))
      (should (eq (funcall call "user x") 'ask))
      (should (equal (funcall call "aws s3 ls") "allow"))
      (let ((process-environment (cons (concat "CLAUDE_CONFIG_DIR=" project)
                                       process-environment)))
        (should (equal (funcall call "user x") "allow"))))))

(ert-deftest agent-shell-claude-rules-unreadable-settings-test ()
  "Everything is asked while a settings file can't be read."
  (agent-shell-claude-rules-tests--with-home home project
    (dolist (text '("{\"permissions\": {\"deny\": [\"Bash(rm *)\"" ; Cut short.
                    "{\"permissions\": {\"deny\": \"Bash(rm *)\"}}"
                    "{\"permissions\": {\"deny\": [{\"tool\": \"Bash\"}]}}"))
      (let ((file (expand-file-name ".claude/settings.json" home)))
        (make-directory (file-name-directory file) t)
        (with-temp-file file
          (insert text)))
      (should (eq (agent-shell-claude-rules-tests--answer
                   '((:kind . "execute") (:command . "ls")))
                  'ask)))))

(ert-deftest agent-shell-claude-rules-command-test ()
  "Command rules match the whole command, or any command it runs."
  (agent-shell-claude-rules-tests--with-home home project
    (pcase-dolist
        (`(,rule ,command ,match)
         '(("Bash(aws *)" "aws s3 ls" certain)
           ("Bash(aws *)" "aws" certain)
           ("Bash(aws *)" "awsume dev" nil)
           ("Bash(aws*)" "awsume dev" certain)
           ("Bash(aws:*)" "aws s3 ls" certain)
           ("Bash(aws:*)" "awsume dev" nil)
           ("Bash(aws)" "aws s3 ls" nil)
           ("Bash(aws)" "aws" certain)
           ("Bash(git * main)" "git push origin main" certain)
           ("Bash(ssh *.example.com)" "ssh host.example.com" certain)
           ("Bash(ssh *.example.com)" "ssh host-example.com" nil)
           ("Bash" "ls" certain)
           ("Bash(*)" "ls" certain)
           ("Bash(rm -rf *)" "rm -rf \\\n  build" certain)
           ("Bash(rm -rf *)" "rm -rf build\nls" certain)
           ("Bash(aws *)" "cd /tmp && aws s3 ls" certain)
           ("Bash(aws *)" "cat x | aws s3 cp - s3://b" certain)
           ("Bash(aws *)" "ls;aws s3 ls" certain)
           ("Bash(aws *)" "ls\naws s3 ls" certain)
           ("Bash(aws *)" "sleep 9 & aws s3 ls" certain)
           ("Bash(aws *)" "echo $(aws s3 ls)" certain)
           ("Bash(aws *)" "echo \"at $(aws s3 ls) now\"" certain)
           ("Bash(aws *)" "echo `aws s3 ls`" certain)
           ("Bash(aws *)" "(aws s3 ls)" certain)
           ("Bash(aws *)" "for r in a b; do aws s3 ls $r; done" certain)
           ("Bash(aws *)" "if ! aws s3 ls; then ls; fi" certain)
           ("Bash(aws *)" "AWS_PROFILE='a b' X=1 aws s3 ls" certain)
           ("Bash(aws *)" "timeout -k 1 5s env X=1 nice -n 5 aws s3 ls" certain)
           ("Bash(aws *)" "find . | xargs -n 1 aws s3 rm" certain)
           ("Bash(aws *)" "bash -c 'cd x && aws s3 ls'" certain)
           ("Bash(aws *)" "/bin/zsh -lc aws s3 ls" certain)
           ("Bash(aws *)" "bash aws.sh" nil)
           ("Bash(aws *)" "echo 'x; aws s3 ls'" nil)
           ("Bash(aws *)" "echo \"x; aws s3 ls\"" nil)
           ("Bash(aws *)" "echo x\\; aws s3 ls" nil)
           ("Bash(aws *)" "grep aws s3.txt" nil)
           ("Bash(aws *)" nil possible)
           ("Read(aws)" "aws" nil)))
      (should (equal (list rule command match)
                     (list rule command
                           (agent-shell-claude-rules-tests--match
                            rule `((:kind . "execute") (:tool-name . "Bash")
                                   (:raw-input . ((command . ,command)))))))))))

(ert-deftest agent-shell-claude-rules-path-test ()
  "File rules match as gitignore patterns below the root their start names."
  (agent-shell-claude-rules-tests--with-home home project
    (pcase-dolist
        (`(,pattern ,path ,match)
         `(("//**/secrets/**" "/data/secrets/key" certain)
           ("//**/secrets/**" "/data/a/secrets/b/key" certain)
           ("//**/secrets/**" "/data/secretsfile" nil)
           ("//**/*AGENTS.md" "/data/a/AGENTS.md" certain)
           ("//**/*AGENTS.md" "/data/a/AGENTS.md.bak" nil)
           ("//data/*.pem" "/data/a.pem" certain)
           ("//data/*.pem" "/data/a/b.pem" nil)
           ("//c/data/**" "c:/data/a" ,(and (eq system-type 'windows-nt) 'certain))
           ("~/.ssh/**" ,(expand-file-name ".ssh/a/id" home) certain)
           ("~/.ssh/*" ,(expand-file-name ".ssh/id" home) certain)
           ("~/.ssh" ,(expand-file-name ".ssh/id" home) certain)
           ("~/.ssh/**" "/other/.ssh/id" nil)
           ("**/.env" "/data/.env" certain)
           ("**/.env" "/data/x.env" nil)
           ("**/.env.*" "/data/.env.local" certain)
           (".env" ,(expand-file-name "a/.env" project) certain)
           ("./.env" ,(expand-file-name ".env" project) certain)
           ("./.env" ,(expand-file-name "a/.env" project) nil)
           ("./.env" ".env" certain)
           ("src/*.el" ,(expand-file-name "src/a.el" project) certain)
           ("src/*.el" "/elsewhere/src/a.el" nil)
           ("src/**/x.el" ,(expand-file-name "src/x.el" project) certain)
           ("src/**/x.el" ,(expand-file-name "src/a/b/x.el" project) certain)
           ("/docs/**" ,(expand-file-name "docs/a" project) certain)
           ("/docs/**" ,(expand-file-name ".claude/docs/a" home) certain)
           ("/docs/**" "/docs/a" nil)
           ("//data/file?.[ch]" "/data/file1.c" certain)
           ("//data/file?.[ch]" "/data/file1.o" nil)
           ("*" "/data/a" certain)))
      (should (equal (list pattern path match)
                     (list pattern path
                           (agent-shell-claude-rules-tests--match
                            (format "Read(%s)" pattern)
                            `((:kind . "read") (:tool-name . "Read")
                              (:raw-input . ((file_path . ,path)))))))))
    ;; A link matches by its own name and by its target's.
    (let ((target (expand-file-name "keys/id" home))
          (link (expand-file-name "link" project)))
      (make-directory (file-name-directory target))
      (write-region "" nil target nil 'silent)
      (skip-unless (ignore-errors (make-symbolic-link target link) t))
      (dolist (pattern '("~/keys/**" "./link"))
        (should (eq (agent-shell-claude-rules-tests--match
                     (format "Read(%s)" pattern)
                     `((:tool-name . "Read") (:raw-input . ((file_path . ,link)))))
                    'certain))))))

(ert-deftest agent-shell-claude-rules-tool-test ()
  "Rules cover the tools Claude Code says, and other agents' by their kind."
  (agent-shell-claude-rules-tests--with-home home project
    (pcase-dolist
        (`(,rule ,tool-call ,match)
         '(("Edit(//d/**)" ((:tool-name . "Write") (:raw-input . ((file_path . "/d/a")))) certain)
           ("Edit(//d/**)" ((:tool-name . "NotebookEdit") (:raw-input . ((notebook_path . "/d/a")))) certain)
           ("Write(//d/**)" ((:tool-name . "Edit") (:raw-input . ((file_path . "/d/a")))) certain)
           ("Read(//d/**)" ((:tool-name . "Edit") (:raw-input . ((file_path . "/d/a")))) nil)
           ("Read(//d/**)" ((:tool-name . "Grep") (:raw-input . ((path . "/d")))) certain)
           ("Read(//d/*)" ((:tool-name . "Glob") (:raw-input . ((path . "/d")))) certain)
           ("Read(//d/**)" ((:tool-name . "Grep") (:raw-input . ((pattern . "x")))) nil)
           ("Read(//d/**)" ((:tool-name . "Read")) possible)
           ("Edit(//d/**)" ((:kind . "edit") (:diffs . (((:file . "/e/a")) ((:file . "/d/a"))))) certain)
           ("Edit(//d/**)" ((:kind . "delete") (:locations . [((path . "/d/a"))])) certain)
           ("Read(//d/**)" ((:kind . "read") (:raw-input . ((path . "/d/a")))) certain)
           ("Bash(aws *)" ((:kind . "read") (:command . "aws s3 ls")) certain)
           ("Bash(aws *)" ((:kind . "execute")) possible)
           ("mcp__docs" ((:tool-name . "mcp__docs__search")) certain)
           ("mcp__docs" ((:tool-name . "mcp__docstore__search")) nil)
           ("mcp__docs__*" ((:tool-name . "mcp__docs__search")) certain)
           ("mcp__docs__get*" ((:tool-name . "mcp__docs__search")) nil)
           ("mcp__docs__search" ((:tool-name . "mcp__docs__search")) certain)
           ("WebFetch" ((:kind . "fetch")) certain)
           ("WebFetch(domain:example.com)"
            ((:tool-name . "WebFetch") (:raw-input . ((url . "https://example.com/a")))) certain)
           ("WebFetch(domain:example.com)"
            ((:tool-name . "WebFetch") (:raw-input . ((url . "https://example.org/a")))) nil)
           ("WebFetch(domain:*.example.com)"
            ((:tool-name . "WebFetch") (:raw-input . ((url . "https://a.example.com")))) certain)
           ("WebFetch(domain:example.com)" ((:tool-name . "WebFetch")) possible)
           ("Agent(plan)" ((:tool-name . "Task")) possible)
           ("Workflow" ((:tool-name . "Workflow")) certain)
           ("Workflow" ((:tool-name . "Read")) nil)))
      (should (equal (list rule tool-call match)
                     (list rule tool-call
                           (agent-shell-claude-rules-tests--match rule tool-call)))))))

(ert-deftest agent-shell-claude-rules-uncertain-deny-asks-test ()
  "A deny rule that may match asks, rather than rejecting or allowing."
  (agent-shell-claude-rules-tests--with-home home project
    (agent-shell-claude-rules-tests--write (expand-file-name ".claude/settings.json" home)
                                           :deny '("Agent(plan)"))
    (should (eq (agent-shell-claude-rules-tests--answer '((:tool-name . "Agent"))) 'ask))
    (should (equal (agent-shell-claude-rules-tests--answer '((:tool-name . "Read"))) "allow"))))

(ert-deftest agent-shell-claude-rules-request-knows-its-tool-test ()
  "A permission request reaches the responder with the name of Claude's tool."
  (with-temp-buffer
    (let* ((agent-shell--state (agent-shell--make-state :buffer (current-buffer)))
           (tool-call nil)
           (agent-shell-permission-responder-function
            (lambda (permission)
              (setq tool-call (map-elt permission :tool-call)))))
      (cl-letf (((symbol-function 'agent-shell--update-fragment) #'ignore)
                ((symbol-function 'agent-shell--append-transcript) #'ignore))
        (setq major-mode 'agent-shell-mode)
        (map-put! agent-shell--state :active-requests '(((:method . "session/prompt"))))
        (agent-shell--on-notification
         :state agent-shell--state
         :acp-notification '((method . "session/update")
                             (params . ((update . ((sessionUpdate . "tool_call")
                                                   (_meta . ((claudeCode . ((toolName . "mcp__chat__send")))))
                                                   (toolCallId . "tc-1")
                                                   (title . "send")
                                                   (kind . "other")
                                                   (status . "pending")))))))
        (agent-shell--on-request
         :state agent-shell--state
         :acp-request '((id . 1)
                        (method . "session/request_permission")
                        (params . ((toolCall . ((toolCallId . "tc-1")
                                                (title . "send")))
                                   (options . [((kind . "allow_once")
                                                (name . "Allow")
                                                (optionId . "allow"))])))))
        (should (equal (map-elt tool-call :tool-name) "mcp__chat__send"))))))

(provide 'agent-shell-claude-rules-tests)

;;; agent-shell-claude-rules-tests.el ends here
