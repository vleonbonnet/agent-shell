;;; agent-shell-line-diff-tests.el --- Tests for diffs found in Lisp -*- lexical-binding: t; -*-

(eval-when-compile
  (require 'cl-lib))
(require 'ert)
(require 'agent-shell)
(require 'agent-shell-line-diff)

;;; Code:

(cl-defun agent-shell-line-diff-tests--process-output (&key old new context)
  "Return what `diff-command' prints for OLD, NEW and CONTEXT, without headers."
  (with-temp-buffer
    (agent-shell-line-diff--insert-from-process :old old :new new :context context)
    (goto-char (point-min))
    (when (looking-at "^---")
      (delete-region (point) (progn (forward-line 2) (point))))
    (buffer-string)))

(defun agent-shell-line-diff-tests--counts (text)
  "Return the added and removed line counts of diff output TEXT."
  (let ((lines (split-string text "\n")))
    (list (cons :added (seq-count (lambda (line) (string-prefix-p "+" line)) lines))
          (cons :removed (seq-count (lambda (line) (string-prefix-p "-" line)) lines)))))

(defmacro agent-shell-line-diff-tests--counting-processes (count &rest body)
  "Run BODY, setting COUNT to the number of processes it ran."
  (declare (indent 1))
  `(let ((call (symbol-function 'call-process)))
     (setq ,count 0)
     (cl-letf (((symbol-function 'call-process)
                (lambda (&rest args)
                  (setq ,count (1+ ,count))
                  (apply call args))))
       ,@body)))

(defun agent-shell-line-diff-tests--lines (from to &optional format-string)
  "Return the lines FROM to TO, each its number in FORMAT-STRING."
  (mapconcat (lambda (i) (format (or format-string "line %d\n") i))
             (number-sequence from to) ""))

(defconst agent-shell-line-diff-tests--edits
  `(("one line replaced" "a\nb\nc\n" "a\nB\nc\n")
    ("a line added first" "a\nb\n" "z\na\nb\n")
    ("a line added last" "a\nb\n" "a\nb\nc\n")
    ("lines removed in the middle"
     ,(agent-shell-line-diff-tests--lines 1 20)
     ,(concat (agent-shell-line-diff-tests--lines 1 8)
              (agent-shell-line-diff-tests--lines 12 20)))
    ("a new file" "" "a\nb\n")
    ("an emptied file" "a\nb\n" "")
    ("no change" "a\nb\n" "a\nb\n")
    ("final newline added" "a\nb" "a\nb\n")
    ("final newline removed" "a\nb\n" "a\nb")
    ("both without final newline" "a\nb" "x\nb")
    ("Windows line ends" "a\r\nb\r\n" "a\r\nc\r\n")
    ("non-ASCII lines" "été\n→ x\n" "été\n← x\n")
    ("changes six lines apart share a hunk"
     ,(agent-shell-line-diff-tests--lines 1 20)
     ,(replace-regexp-in-string "line \\(5\\|12\\)$" "LINE \\1"
                                (agent-shell-line-diff-tests--lines 1 20)))
    ("changes seven lines apart do not"
     ,(agent-shell-line-diff-tests--lines 1 20)
     ,(replace-regexp-in-string "line \\(5\\|13\\)$" "LINE \\1"
                                (agent-shell-line-diff-tests--lines 1 20)))
    ;; Apple's diff keeps the other of the two equal lines.
    ("a run slides to merge with a removal" "a\na\nc\n\n" "c\nc\n\nc\nb\nc\nb\n"
     "@@ -1,4 +1,7 @@\n-a\n-a\n+c\n c\n \n+c\n+b\n+c\n+b\n")
    ("a blank line added among blank lines" "x\n\n\ny\n" "x\n\n\n\ny\n")
    ("a closing paren repeated"
     "(a\n  (b))\n(c)\n" "(a\n  (b)\n  (b2))\n(c)\n"))
  "Edits as (NAME OLD NEW GNU).
GNU is what GNU diff prints, given when other diffs print another text.")

(ert-deftest agent-shell-line-diff-matches-diff-test ()
  "Each edit's displayed diff and line counts are those GNU diff gives."
  (pcase-dolist (`(,name ,old ,new ,gnu) agent-shell-line-diff-tests--edits)
    (let ((diff (list (cons :old old) (cons :new new)))
          (printed (agent-shell-line-diff-tests--process-output
                    :old old :new new :context 3)))
      (when (and gnu
                 (string-search "GNU" (shell-command-to-string
                                       (concat diff-command " --version"))))
        (should (equal (list name printed) (list name gnu))))
      (should (equal (list name (substring-no-properties
                                 (agent-shell--format-diff-as-text diff)))
                     (list name (or gnu printed))))
      (should (equal (list name (agent-shell--diff-line-stats diff))
                     (list name (agent-shell-line-diff-tests--counts
                                 (agent-shell-line-diff-tests--process-output
                                  :old old :new new :context 0))))))))

(ert-deftest agent-shell-line-diff-counts-random-texts-as-diff-test ()
  "Random texts of four distinct lines get diff's counts.
They leave many shortest edits to choose from."
  (random "agent-shell-line-diff-tests")
  (let ((random-text
         (lambda ()
           (let ((lines (mapcar (lambda (_) (nth (random 4) '("a" "b" "" "c")))
                                (make-list (random 12) nil))))
             (concat (string-join lines "\n")
                     (when (and lines (< (random 3) 2)) "\n"))))))
    (dotimes (_ 60)
      (let* ((old (funcall random-text))
             (new (funcall random-text))
             (diff (list (cons :old old) (cons :new new)))
             (expected (agent-shell-line-diff-tests--counts
                        (agent-shell-line-diff-tests--process-output
                         :old old :new new :context 0))))
        (should (equal (list old new (agent-shell--diff-line-stats diff))
                       (list old new expected)))
        (should (equal (list old new (agent-shell-line-diff-tests--counts
                                      (substring-no-properties
                                       (agent-shell--format-diff-as-text diff))))
                       (list old new expected)))))))

(ert-deftest agent-shell-line-diff-counts-lines-like-headers-test ()
  "Changed lines that read as a diff's file header are counted."
  (should (equal (agent-shell--diff-line-stats
                  '((:old . "-- drop it\nselect 1;\n")
                    (:new . "select 1;\n++i;\n++j;\n")))
                 '((:added . 2) (:removed . 1)))))

(ert-deftest agent-shell-line-diff-runs-no-process-test ()
  "A typical edit's counts and diff start no process, and keep their faces."
  (let ((diff `((:old . ,(agent-shell-line-diff-tests--lines 1 30))
                (:new . ,(agent-shell-line-diff-tests--lines 1 30 "line %d, edited\n"))))
        (processes nil)
        (text nil))
    (agent-shell-line-diff-tests--counting-processes processes
      (setq text (agent-shell--format-diff-as-text diff))
      (should (equal (agent-shell--diff-line-stats diff)
                     '((:added . 30) (:removed . 30)))))
    (should (= processes 0))
    (should (string-prefix-p "@@ -1,30 +1,30 @@\n-line 1\n" text))
    (should (eq (get-text-property 0 'font-lock-face text) 'diff-hunk-header))
    (should (eq (get-text-property (1+ (string-search "\n-line 1" text))
                                   'font-lock-face text)
                'diff-removed))
    (should (eq (get-text-property (1+ (string-search "\n+line 1," text))
                                   'font-lock-face text)
                'diff-added))
    (should (get-text-property (1- (length text)) 'agent-shell-markdown-frozen text))))

(ert-deftest agent-shell-line-diff-one-sided-edit-runs-no-process-test ()
  "A new or emptied file needs no search, however long it is."
  (let ((text (agent-shell-line-diff-tests--lines 1 800))
        (processes nil)
        (shown nil))
    (pcase-dolist (`(,old ,new ,stats)
                   `(("" ,text ((:added . 800) (:removed . 0)))
                     (,text "" ((:added . 0) (:removed . 800)))))
      (let ((diff (list (cons :old old) (cons :new new))))
        (agent-shell-line-diff-tests--counting-processes processes
          (setq shown (agent-shell--format-diff-as-text diff))
          (should (equal (agent-shell--diff-line-stats diff) stats)))
        (should (= processes 0))
        (should (equal (substring-no-properties shown)
                       (agent-shell-line-diff-tests--process-output
                        :old old :new new :context 3)))))))

(ert-deftest agent-shell-line-diff-large-edit-runs-diff-test ()
  "An edit changing more lines than the limit shows what diff prints."
  (let* ((old (agent-shell-line-diff-tests--lines 1 4))
         (new (agent-shell-line-diff-tests--lines 1 4 "row %d\n"))
         (diff (list (cons :old old) (cons :new new)))
         (expected (agent-shell-line-diff-tests--process-output
                    :old old :new new :context 3))
         (processes nil))
    (let ((agent-shell-line-diff-max-changes 7))
      (agent-shell-line-diff-tests--counting-processes processes
        (should (equal (substring-no-properties (agent-shell--format-diff-as-text diff))
                       expected))
        (should (equal (agent-shell--diff-line-stats diff)
                       '((:added . 4) (:removed . 4)))))
      (should (= processes 2)))
    (let ((agent-shell-line-diff-max-changes 8))
      (agent-shell-line-diff-tests--counting-processes processes
        (should (equal (substring-no-properties (agent-shell--format-diff-as-text diff))
                       expected)))
      (should (= processes 0)))))

(ert-deftest agent-shell-line-diff-binary-text-runs-diff-test ()
  "A text holding a NUL goes to diff, which reports binary files."
  (let ((processes nil))
    (agent-shell-line-diff-tests--counting-processes processes
      (should (string-prefix-p
               "Binary files "
               (agent-shell--format-diff-as-text
                '((:old . "a\0b\nc\n") (:new . "a\0b\nd\n"))))))
    (should (= processes 1))))

(ert-deftest agent-shell-line-diff-least-changes-test ()
  "The bound sending a rewrite straight to diff counts each side's extra lines."
  (let ((table (make-hash-table :test #'equal)))
    (pcase-dolist (`(,old ,new ,least) '(("a\nb\nc\n" "c\nb\na\n" 0)
                                         ("a\nb\n" "x\ny\nz\n" 5)
                                         ("a\na\nb\n" "a\nb\nb\n" 2)))
      (should (= least
                 (agent-shell-line-diff--least-changes
                  (agent-shell-line-diff--codes (agent-shell-line-diff--lines old) table)
                  (agent-shell-line-diff--codes (agent-shell-line-diff--lines new) table)))))))

(provide 'agent-shell-line-diff-tests)

;;; agent-shell-line-diff-tests.el ends here
