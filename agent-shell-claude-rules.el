;;; agent-shell-claude-rules.el --- Answer permission requests by Claude Code's rules -*- lexical-binding: t; -*-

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
;; `agent-shell-claude-rules-respond' answers permission requests from
;; the "ask" and "deny" rules of Claude Code's settings, and allows
;; everything else:
;;
;;   (setq agent-shell-permission-responder-function
;;         #'agent-shell-claude-rules-respond)
;;
;; Claude Code asks for what a rule covers and for what no rule covers
;; alike, so allowing the second needs the rules read again.
;;
;; A rule is matched as Claude Code documents it at
;; https://code.claude.com/docs/en/permissions, and what can't be read or
;; compared with certainty is asked.  Rules for files don't look inside
;; commands: `Read(.env)' doesn't cover "cat .env".
;;
;; The rules name Claude's tools.  Requests of other agents are matched
;; by the kind of their tool, for example as Bash when it runs a command.
;; No rule matches their MCP tools.

;;; Code:

(eval-when-compile
  (require 'cl-lib))
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'url-parse)

(declare-function agent-shell--raw-input-command "agent-shell")
(declare-function agent-shell-cwd "agent-shell")

(defconst agent-shell-claude-rules--kind-tools
  '(("execute" . ("Bash"))
    ("read" . ("Read"))
    ("edit" . ("Edit"))
    ("write" . ("Edit"))
    ("delete" . ("Edit"))
    ("search" . ("Read" "Glob" "Grep"))
    ("fetch" . ("WebFetch")))
  "Rule names covering each kind of ACP tool call.

For agents not naming their tools.  Those running a command are covered
by \"Bash\" too, whatever their kind.")

(defconst agent-shell-claude-rules--tool-names
  '(("Edit" . ("Edit" "MultiEdit" "NotebookEdit" "Write"))
    ("Write" . ("Edit" "MultiEdit" "NotebookEdit" "Write"))
    ("Read" . ("Glob" "Grep" "LS" "NotebookRead" "Read"))
    ("Agent" . ("Agent" "Task"))
    ("Task" . ("Agent" "Task")))
  "Tools covered by the rule names covering more than the tool they name.")

(defun agent-shell-claude-rules-respond (permission)
  "Answer PERMISSION by the \"ask\" and \"deny\" rules of Claude Code's settings.

Intended for use with `agent-shell-permission-responder-function'.

A tool call matching a \"deny\" rule is rejected and one matching an
\"ask\" rule is asked.  Plans and changes of mode are always asked, as is
everything while a settings file can't be read.  ANYTHING ELSE IS
ALLOWED, whether or not an \"allow\" rule covers it.

Return non-nil when PERMISSION was answered."
  (let* ((tool-call (map-elt permission :tool-call))
         (rules (agent-shell-claude-rules--load))
         (match (lambda (key)
                  (agent-shell-claude-rules--strongest-match
                   :rules (map-elt rules key) :tool-call tool-call))))
    (cond
     ((or (equal (map-elt tool-call :kind) "switch_mode")
          (map-contains-key (map-elt tool-call :raw-input) 'plan)
          (map-elt rules :unreadable))
      nil)
     ((eq (funcall match :deny) 'certain)
      (agent-shell-claude-rules--answer :permission permission :kind "reject_once"))
     ((or (funcall match :deny)
          (funcall match :ask))
      nil)
     (t
      (agent-shell-claude-rules--answer :permission permission :kind "allow_once")))))

(cl-defun agent-shell-claude-rules--answer (&key permission kind)
  "Answer PERMISSION with its option of KIND, returning nil when it has none."
  (when-let* ((option (seq-find (lambda (option)
                                  (equal (map-elt option :kind) kind))
                                (map-elt permission :options))))
    (funcall (map-elt permission :respond) (map-elt option :option-id))
    t))

;;; Settings

(defun agent-shell-claude-rules--files ()
  "Return the settings files holding rules for the current directory.

Those of the user, the organization, then the project."
  (let ((user (or (getenv "CLAUDE_CONFIG_DIR") "~/.claude"))
        (project (expand-file-name ".claude" (agent-shell-cwd))))
    (seq-uniq
     (mapcar #'expand-file-name
             (list (expand-file-name "settings.json" user)
                   (expand-file-name "remote-settings.json" user)
                   (pcase system-type
                     ('darwin "/Library/Application Support/ClaudeCode/managed-settings.json")
                     ('windows-nt "C:/Program Files/ClaudeCode/managed-settings.json")
                     (_ "/etc/claude-code/managed-settings.json"))
                   (expand-file-name "settings.json" project)
                   (expand-file-name "settings.local.json" project))))))

(defun agent-shell-claude-rules--load ()
  "Return the rules of `agent-shell-claude-rules--files'.

Each comes with the directory of its file.  For example:

  ((:ask . (((:rule . \"Bash(aws *)\") (:directory . \"~/.claude/\"))))
   (:deny . (((:rule . \"Read(.env)\") (:directory . \"~/.claude/\"))))
   (:unreadable . nil))

:unreadable is non-nil when a file exists and its rules can't be read."
  (let ((ask nil)
        (deny nil)
        (unreadable nil))
    (dolist (file (seq-filter #'file-exists-p (agent-shell-claude-rules--files)))
      (condition-case err
          (let* ((settings (with-temp-buffer
                             (insert-file-contents file)
                             (json-parse-buffer :object-type 'alist
                                                :array-type 'list
                                                :null-object nil)))
                 (read-rules (lambda (key)
                               (mapcar (lambda (rule)
                                         (unless (stringp rule)
                                           (error "Not a rule: %S" rule))
                                         (list (cons :rule rule)
                                               (cons :directory (file-name-directory file))))
                                       (map-nested-elt settings (list 'permissions key))))))
            (setq ask (append ask (funcall read-rules 'ask))
                  deny (append deny (funcall read-rules 'deny))))
        (error
         (setq unreadable t)
         (message "Asking for every permission, can't read rules in %s: %s"
                  file (error-message-string err)))))
    (list (cons :ask ask)
          (cons :deny deny)
          (cons :unreadable unreadable))))

;;; Matching

(cl-defun agent-shell-claude-rules--strongest-match (&key rules tool-call)
  "Return how the RULES matching TOOL-CALL best do.

`certain', `possible' when none is certain but one can't be ruled out, or
nil when none matches."
  (let ((matches (seq-keep (lambda (rule)
                             (agent-shell-claude-rules--match :rule rule :tool-call tool-call))
                           rules)))
    (if (memq 'certain matches)
        'certain
      (seq-first matches))))

(cl-defun agent-shell-claude-rules--match (&key rule tool-call)
  "Return `certain' or `possible' if RULE matches TOOL-CALL, nil otherwise.

RULE is as in `agent-shell-claude-rules--load'.  For example:

  \"Bash(aws *)\" and an \"execute\" tool call of \"aws s3 ls\" => certain
  \"Agent(plan)\" and a call of \"Agent\" => possible
  \"Bash\" and a call of \"Read\" => nil"
  (pcase-let* ((`(,name . ,specifier) (agent-shell-claude-rules--parse (map-elt rule :rule))))
    (cond
     ((not (agent-shell-claude-rules--covers-tool-p :name name :tool-call tool-call))
      nil)
     ((member specifier '(nil "" "*" ":*"))
      'certain)
     ((member name '("Bash" "PowerShell"))
      (agent-shell-claude-rules--match-values
       :values (when-let* ((command (agent-shell-claude-rules--command tool-call)))
                 (agent-shell-claude-rules--subcommands command))
       :regexps (list (agent-shell-claude-rules--command-regexp specifier))))
     ((member name '("Read" "Edit" "Write"))
      (agent-shell-claude-rules--match-values
       :values (agent-shell-claude-rules--paths tool-call)
       :regexps (agent-shell-claude-rules--path-regexps
                 :pattern specifier :directory (map-elt rule :directory))))
     ((and (equal name "WebFetch") (string-prefix-p "domain:" specifier))
      (agent-shell-claude-rules--match-values
       :values (when-let* ((url (map-nested-elt tool-call '(:raw-input url)))
                           ((stringp url))
                           (host (url-host (url-generic-parse-url url))))
                 (list host))
       :regexps (list (agent-shell-claude-rules--glob-regexp
                       (string-remove-prefix "domain:" specifier)))))
     (t
      'possible))))

(defun agent-shell-claude-rules--parse (rule)
  "Split RULE into its tool name and what its parentheses hold, or nil.

  \"Bash(aws *)\" => (\"Bash\" . \"aws *\")
  \"WebFetch\"    => (\"WebFetch\" . nil)"
  (if (string-match "\\`\\([^(]+\\)(\\([^\0]*\\))\\'" rule)
      (cons (string-trim (match-string 1 rule)) (match-string 2 rule))
    (cons (string-trim rule) nil)))

(cl-defun agent-shell-claude-rules--covers-tool-p (&key name tool-call)
  "Return non-nil if rules named NAME are about TOOL-CALL's tool.

\"mcp__docs\" and \"mcp__docs__*\" cover every tool of that MCP server."
  (if-let* ((tool (map-elt tool-call :tool-name)))
      (if (string-prefix-p "mcp__" name)
          (or (string-match-p (agent-shell-claude-rules--glob-regexp name) tool)
              (string-prefix-p (concat name "__") tool))
        (member tool (map-elt agent-shell-claude-rules--tool-names name (list name))))
    (or (member (if (equal name "Write") "Edit" name)
                (map-elt agent-shell-claude-rules--kind-tools (map-elt tool-call :kind)))
        (and (equal name "Bash")
             (agent-shell-claude-rules--command tool-call)))))

(cl-defun agent-shell-claude-rules--match-values (&key values regexps)
  "Return `certain' if any of REGEXPS matches any of VALUES, nil otherwise.
Without VALUES, what the tool acts on is unknown: return `possible'."
  (let ((case-fold-search t))
    (cond ((not values)
           'possible)
          ((seq-some (lambda (value)
                       (seq-some (lambda (regexp) (string-match-p regexp value)) regexps))
                     values)
           'certain))))

(defun agent-shell-claude-rules--glob-regexp (glob)
  "Return a regexp matching whole strings by GLOB, whose \"*\" match anything."
  (concat "\\`" (mapconcat #'regexp-quote (split-string glob "\\*") "[^\0]*") "\\'"))

;;; Commands

(defun agent-shell-claude-rules--command (tool-call)
  "Return the command TOOL-CALL runs, or nil when it's unknown."
  (let ((command (or (map-elt tool-call :command)
                     (agent-shell--raw-input-command (map-elt tool-call :raw-input)))))
    (and (stringp command)
         (not (string-blank-p command))
         command)))

(defun agent-shell-claude-rules--command-regexp (specifier)
  "Return a regexp matching the commands a Bash rule's SPECIFIER does.

\"aws *\" and its older form \"aws:*\" match \"aws\" and \"aws s3\", not
\"awsume\", which \"aws*\" does."
  (if (string-match "\\`\\([^\0]*[^ ]\\)\\(?: +\\|:\\)\\*\\'" specifier)
      (concat (string-remove-suffix
               "\\'" (agent-shell-claude-rules--glob-regexp (match-string 1 specifier)))
              "\\(?:[ \t\n][^\0]*\\)?\\'")
    (agent-shell-claude-rules--glob-regexp specifier)))

(defun agent-shell-claude-rules--subcommands (command)
  "Return COMMAND and each command it runs, without what launches them.

For example:

  \"cd /src && FOO=1 timeout 5 aws s3 ls | wc -l\"
  => (\"cd /src && FOO=1 timeout 5 aws s3 ls | wc -l\"
      \"cd /src\"
      \"FOO=1 timeout 5 aws s3 ls\"
      \"aws s3 ls\"
      \"wc -l\")"
  (seq-uniq
   (cons (string-trim command)
         (seq-mapcat (lambda (part)
                       (let* ((launched (agent-shell-claude-rules--strip-launchers part))
                              (script (agent-shell-claude-rules--shell-script launched)))
                         (append (list part launched)
                                 (when script
                                   (agent-shell-claude-rules--subcommands script)))))
                     (agent-shell-claude-rules--split-command command)))))

(defun agent-shell-claude-rules--shell-script (command)
  "Return the script COMMAND gives a shell to run, or nil if it doesn't.

  \"/bin/zsh -lc \\='aws s3 ls\\='\" => \"aws s3 ls\"
  \"bash build.sh\"              => nil"
  (when (string-match (rx bos (? (* (not (any " \t\n"))) "/") (? (or "ba" "da" "k" "z")) "sh"
                          (* (+ (any " \t")) (or "-" "+") (+ (not (any " \t\n"))))
                          (+ (any " \t")) "-" (* (any "a-z")) "c"
                          (+ (any " \t\n")) (group (+ anychar)) eos)
                      command)
    (let ((script (match-string 1 command)))
      (if (string-match (rx bos (group (any "'\"")) (group (* anychar)) (backref 1)) script)
          (match-string 2 script)
        script))))

(defun agent-shell-claude-rules--split-command (command)
  "Split COMMAND where the shell starts another command.

Not at separators inside quotes, except for the commands double quotes
substitute.  For example:

  \"a; echo \\='b; c\\=' \\\"$(d)\\\"\" => (\"a\" \"echo \\='b; c\\=' \\\"\" \"d\" \"\\\"\")"
  (with-temp-buffer
    ;; A backslash before a newline joins two lines.
    (insert (string-replace "\\\n" " " command))
    (goto-char (point-min))
    (let ((parts nil)
          (start (point-min))
          (in-double-quotes nil)
          ;; Whether each parenthesis still open is inside double quotes.
          (nesting nil))
      (while (re-search-forward "\\\\.\\|['\"`]\\|\\$(\\|[;&|\n(){}]" nil t)
        (let ((token (match-string 0))
              (token-start (match-beginning 0)))
          (cond
           ((string-prefix-p "\\" token))
           ((equal token "\"")
            (setq in-double-quotes (not in-double-quotes)))
           ((and in-double-quotes
                 (not (member token '("`" "$(")))))
           ((equal token "'")
            (unless (search-forward "'" nil t)
              (goto-char (point-max))))
           (t
            (push (buffer-substring start token-start) parts)
            (setq start (point))
            (pcase token
              ((or "(" "$(")
               (push in-double-quotes nesting)
               (setq in-double-quotes nil))
              (")"
               (setq in-double-quotes (pop nesting))))))))
      (push (buffer-substring start (point-max)) parts)
      (seq-remove #'string-empty-p (mapcar #'string-trim (nreverse parts))))))

(defun agent-shell-claude-rules--strip-launchers (command)
  "Return COMMAND without the words that only launch another one.

  \"if ! FOO=1 sudo nice -n 5 make all\" => \"sudo nice -n 5 make all\"
  \"timeout -k 1 5s make all\"          => \"make all\""
  (let ((launcher (rx bos
                      (or (seq (any "A-Za-z_") (* (any "A-Za-z0-9_")) (? "+") "="
                               (* (or (seq "'" (* (not "'")) "'")
                                      (seq "\"" (* (or (seq "\\" anychar) (not (any "\"\\")))) "\"")
                                      (seq "\\" anychar)
                                      (not (any " \t\n'\"\\")))))
                          (seq (or "!" "do" "elif" "else" "if" "then" "until" "while"))
                          (seq (or "builtin" "command" "env" "exec" "nice" "nohup"
                                   "stdbuf" "time" "timeout" "xargs")
                               ;; Its options, and the numbers they take.
                               (* (+ (any " \t")) (or (seq "-" (* (not (any " \t\n"))))
                                                      (seq (+ digit) (* (any ".0-9smhd")))))))
                      (+ (any " \t\n")))))
    (while (string-match launcher command)
      (setq command (substring command (match-end 0))))
    command))

;;; Paths

(defun agent-shell-claude-rules--paths (tool-call)
  "Return the absolute paths TOOL-CALL acts on, also with links resolved.

A search acts on what a directory holds, by default the working one.
That is returned as \"/src/*\" for example, after \"/src\"."
  (let* ((raw-input (map-elt tool-call :raw-input))
         (cwd (agent-shell-cwd))
         (search (if-let* ((tool (map-elt tool-call :tool-name)))
                     (member tool '("Glob" "Grep" "LS"))
                   (equal (map-elt tool-call :kind) "search")))
         (paths (seq-filter
                 #'stringp
                 (append (seq-map (lambda (key) (map-elt raw-input key))
                                  '(file_path notebook_path path filepath fileName))
                         (seq-map (lambda (diff) (map-elt diff :file))
                                  (map-elt tool-call :diffs))
                         (seq-map (lambda (location) (map-elt location 'path))
                                  (map-elt tool-call :locations))))))
    (when (and search (not paths))
      (setq paths (list cwd)))
    (seq-uniq (seq-mapcat (lambda (path)
                            (let* ((path (directory-file-name (expand-file-name path cwd)))
                                   (paths (list path (file-truename path))))
                              (append paths
                                      (when search
                                        (seq-map (lambda (path) (file-name-concat path "*"))
                                                 paths)))))
                          paths))))

(cl-defun agent-shell-claude-rules--path-regexps (&key pattern directory)
  "Return regexps, any of which matches the paths a rule's PATTERN does.

PATTERN is a gitignore one, below a root its start names:

  \"//etc/**\"   the root directory
  \"~/.ssh/**\"  the home directory
  \"/src/**\"    the project, or DIRECTORY, that of the settings file
  \"src/**\"     the working directory
  \"**/.env\"    any directory
  \".env\"       any directory, having no slash"
  (let ((cwd (agent-shell-cwd)))
    (pcase pattern
      ((rx bos "//" (let rest (* anychar)))
       ;; "//c/Users" is how a rule names "c:/Users".
       (seq-uniq
        (list (agent-shell-claude-rules--path-regexp :root "/" :pattern rest)
              (agent-shell-claude-rules--path-regexp
               :root ""
               :pattern (replace-regexp-in-string "\\`\\([A-Za-z]\\)/" "\\1:/" rest)))))
      ((rx bos "~/" (let rest (* anychar)))
       (list (agent-shell-claude-rules--path-regexp
              :root (expand-file-name "~/") :pattern rest)))
      ((rx bos "/" (let rest (* anychar)))
       (seq-map (lambda (root)
                  (agent-shell-claude-rules--path-regexp :root root :pattern rest))
                (seq-uniq (list cwd directory))))
      ((or (rx bos "**/")
           (pred (lambda (pattern)
                   (not (string-search "/" (string-remove-suffix "/" pattern))))))
       (list (agent-shell-claude-rules--path-regexp
              :root "" :pattern (concat "**/" (string-remove-prefix "**/" pattern)))))
      (_
       (list (agent-shell-claude-rules--path-regexp
              :root cwd :pattern (string-remove-prefix "./" pattern)))))))

(cl-defun agent-shell-claude-rules--path-regexp (&key root pattern)
  "Return a regexp matching the paths gitignore PATTERN does below ROOT.

As for gitignore, a pattern matching a directory matches all it holds.
For example, ROOT \"/src/\" and PATTERN \"**/keys\" match \"/src/keys\" and
\"/src/a/keys/b\", not \"/src/monkeys\"."
  (concat "\\`"
          (regexp-quote (if (string-empty-p root)
                            root
                          (file-name-as-directory (expand-file-name root))))
          (replace-regexp-in-string
           "/\\'" ""
           (mapconcat (lambda (component)
                        (if (equal component "**")
                            "\\(?:[^\0]*/\\)?"
                          (concat (string-replace
                                   "[^\0]" "[^/]"
                                   (string-remove-prefix
                                    "\\`" (string-remove-suffix
                                           "\\'" (wildcard-to-regexp component))))
                                  "/")))
                      ;; What a directory holds is matched anyway.
                      (split-string (string-remove-suffix "/**" pattern) "/" t)
                      "")
           t t)
          "\\(?:/[^\0]*\\)?\\'"))

(provide 'agent-shell-claude-rules)

;;; agent-shell-claude-rules.el ends here
