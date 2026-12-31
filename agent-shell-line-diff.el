;;; agent-shell-line-diff.el --- Unified diffs of texts, found in Lisp -*- lexical-binding: t; -*-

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
;; `agent-shell-line-diff-insert' inserts what `diff -U' prints for two
;; texts, without writing them to files and running a process.  An edit's
;; tool call needs its diff three times, and restoring a session replays
;; every past edit at once, so those processes added up to minutes where
;; starting one is slow.
;;
;; As in GNU diff, identical ends are matched first, the middle is
;; searched by Myers' algorithm, and runs of changes then slide (diff's
;; `shift_boundaries') within the context shown.  Where several equal
;; lines could be kept, GNU diff sometimes keeps another one, always with
;; the same counts of added and removed lines.

;;; Code:

(eval-when-compile
  (require 'cl-lib))
(require 'diff)
(require 'seq)

(defvar agent-shell-line-diff-max-changes 500
  "Most changed lines to search for in Lisp.

The search grows with the square of that number.  An edit changing more
runs `diff-command' instead, which takes about as long as starting it.")

(cl-defun agent-shell-line-diff-insert (&key old new context)
  "Insert what `diff -UCONTEXT' prints comparing texts OLD and NEW.

For example, with OLD \"a\\nb\\n\", NEW \"a\\nc\\n\" and CONTEXT 3, inserts:

  --- old
  +++ new
  @@ -1,2 +1,2 @@
   a
  -b
  +c

Identical texts insert nothing.  An edit changing more than
`agent-shell-line-diff-max-changes' lines, or a text holding a NUL,
which diff calls binary, runs `diff-command'."
  (let* ((old (or old ""))
         (new (or new ""))
         (old-lines (agent-shell-line-diff--lines old))
         (new-lines (agent-shell-line-diff--lines new))
         (table (make-hash-table :test #'equal))
         (changes (unless (or (string-search "\0" old)
                              (string-search "\0" new))
                    (agent-shell-line-diff--changes
                     :old (agent-shell-line-diff--codes old-lines table)
                     :new (agent-shell-line-diff--codes new-lines table)
                     :limit agent-shell-line-diff-max-changes
                     :horizon context))))
    (cond
     ((not changes)
      (agent-shell-line-diff--insert-from-process :old old :new new :context context))
     ((or (seq-contains-p (car changes) t)
          (seq-contains-p (cdr changes) t))
      (insert "--- old\n+++ new\n"
              (agent-shell-line-diff--format-hunks
               :old-lines old-lines
               :new-lines new-lines
               :steps (agent-shell-line-diff--steps changes)
               :context context))))))

(cl-defun agent-shell-line-diff--insert-from-process (&key old new context)
  "Insert what `diff-command' prints comparing OLD and NEW with CONTEXT lines."
  (let ((old-file (make-temp-file "agent-shell-old"))
        (new-file (make-temp-file "agent-shell-new"))
        (coding-system-for-write 'utf-8-unix)
        (coding-system-for-read 'utf-8-unix))
    (unwind-protect
        (progn
          (write-region old nil old-file nil 'silent)
          (write-region new nil new-file nil 'silent)
          (call-process diff-command nil t nil (format "-U%d" context) old-file new-file))
      (delete-file old-file)
      (delete-file new-file))))

(defun agent-shell-line-diff--lines (text)
  "Return TEXT's lines as a vector.

A last line lacking its newline is a list of it, so that, as for diff,
it differs from the same line ending in one.  For example:

  \"a\\nb\" => [\"a\" (\"b\")]"
  (if (string-empty-p text)
      []
    (let ((lines (split-string text "\n")))
      (if (string-suffix-p "\n" text)
          (vconcat (butlast lines))
        (vconcat (butlast lines) (list (last lines)))))))

(defun agent-shell-line-diff--codes (lines table)
  "Return LINES as a vector of numbers, equal lines sharing TABLE's number.

For example, with an empty TABLE, [\"a\" \"b\" \"a\"] => [0 1 0]."
  (let ((codes (make-vector (length lines) 0)))
    (dotimes (i (length lines))
      (aset codes i (or (gethash (aref lines i) table)
                        (puthash (aref lines i) (hash-table-count table) table))))
    codes))

(cl-defun agent-shell-line-diff--changes (&key old new limit horizon)
  "Return the lines a shortest edit turning code vector OLD into NEW changes.

The value is (OLD-CHANGED . NEW-CHANGED), two bool vectors.  Identical
ends are matched first.  A middle that only adds or only removes lines
changes all of them, any other is searched, and the runs of changes then
slide within HORIZON lines of the ends.

Return nil when a search would find more than LIMIT changed lines."
  (let* ((old-count (length old))
         (new-count (length new))
         (old-changed (make-bool-vector old-count nil))
         (new-changed (make-bool-vector new-count nil))
         (start 0)
         (old-end old-count)
         (new-end new-count))
    (while (and (< start old-count)
                (< start new-count)
                (= (aref old start) (aref new start)))
      (setq start (1+ start)))
    (while (and (> old-end start)
                (> new-end start)
                (= (aref old (1- old-end)) (aref new (1- new-end))))
      (setq old-end (1- old-end)
            new-end (1- new-end)))
    (when (cond ((or (= old-end start) (= new-end start))
                 (dotimes (i (- old-end start))
                   (aset old-changed (+ start i) t))
                 (dotimes (i (- new-end start))
                   (aset new-changed (+ start i) t))
                 t)
                ((<= (agent-shell-line-diff--least-changes old new) limit)
                 (agent-shell-line-diff--search
                  :old old :new new :start start :old-end old-end :new-end new-end
                  :limit limit :old-changed old-changed :new-changed new-changed)))
      (let ((from (max 0 (- start horizon)))
            (kept-suffix (max 0 (- old-count old-end horizon))))
        (agent-shell-line-diff--slide :codes old :changed old-changed :other new-changed
                                      :from from :to (- old-count kept-suffix))
        (agent-shell-line-diff--slide :codes new :changed new-changed :other old-changed
                                      :from from :to (- new-count kept-suffix)))
      (cons old-changed new-changed))))

(defun agent-shell-line-diff--least-changes (old new)
  "Return the fewest lines an edit turning code vector OLD into NEW can change.

Every copy of a line that one side holds more of than the other changes.
For example, [0 0 1] and [0 1 1] => 2."
  (let ((balance (make-hash-table))
        (least 0))
    (seq-doseq (code old)
      (puthash code (1+ (gethash code balance 0)) balance))
    (seq-doseq (code new)
      (puthash code (1- (gethash code balance 0)) balance))
    (maphash (lambda (_code count)
               (setq least (+ least (abs count))))
             balance)
    least))

(cl-defun agent-shell-line-diff--search (&key old new start old-end new-end limit old-changed new-changed)
  "Mark the lines a shortest edit turning OLD into NEW changes.

OLD and NEW are code vectors, compared from START to OLD-END and NEW-END
by Myers' algorithm.  The changes are set in the bool vectors
OLD-CHANGED and NEW-CHANGED.

Return nil, marking nothing, when more than LIMIT lines change."
  (let* ((rows (- old-end start))
         (columns (- new-end start))
         (most (+ rows columns))
         (offset (1+ most))
         ;; Element OFFSET + K is the furthest row reached on diagonal K.
         (frontier (make-vector (+ (* 2 most) 3) 0))
         (trace nil)
         (found nil)
         (d 0))
    (while (and (not found) (<= d (min most limit)))
      (push (seq-subseq frontier (- offset d 1) (+ offset d 2)) trace)
      (let ((k (- d)))
        (while (and (not found) (<= k d))
          (let* ((below (aref frontier (+ offset k -1)))
                 (above (aref frontier (+ offset k 1)))
                 (x (if (or (= k (- d))
                            (and (/= k d) (< below above)))
                        above
                      (1+ below)))
                 (y (- x k)))
            (while (and (< x rows)
                        (< y columns)
                        (= (aref old (+ start x)) (aref new (+ start y))))
              (setq x (1+ x)
                    y (1+ y)))
            (aset frontier (+ offset k) x)
            (setq found (and (>= x rows) (>= y columns))))
          (setq k (+ k 2))))
      (setq d (1+ d)))
    (when found
      (let ((x rows)
            (y columns)
            (d (1- (length trace))))
        ;; Back from the end, each slice holding diagonals -D-1 to D+1.
        (dolist (slice trace)
          (let* ((k (- x y))
                 (previous (if (or (= k (- d))
                                   (and (/= k d)
                                        (< (aref slice (+ k d))
                                           (aref slice (+ k d 2)))))
                               (1+ k)
                             (1- k)))
                 (previous-x (aref slice (+ previous d 1)))
                 (previous-y (- previous-x previous)))
            (when (> d 0)
              (if (= previous (1+ k))
                  (aset new-changed (+ start previous-y) t)
                (aset old-changed (+ start previous-x) t)))
            (setq x previous-x
                  y previous-y
                  d (1- d)))))
      t)))

(cl-defun agent-shell-line-diff--slide (&key codes changed other from to)
  "Slide the runs of CHANGED lines between FROM and TO as diff does.

A port of GNU diff's `shift_boundaries'.  CODES are the text's line
codes and OTHER the other text's changed lines, also starting at FROM,
as the lines before it are the same in both.

A run moves up while the line above equals its last line, merging with
the runs it meets, then down while its first line equals the one below,
and back up to where the other text changes too, so that a replacement
reads as one block."
  (let* (;; Copies of the lines compared, between an unchanged line
         ;; before and one after.  Line N of the range is at index N + 1.
         (window (vconcat [nil] (substring (vconcat changed) from to) [nil]))
         (other-window (vconcat [nil] (substring (vconcat other) from) [nil]))
         (base (1- from))
         (end (1+ (- to from)))
         (i 1)
         (j 1)
         (start nil)
         (run nil)
         (corresponding nil))
    (while (progn
             (while (and (< i end) (not (aref window i)))
               (while (prog1 (aref other-window j)
                        (setq j (1+ j))))
               (setq i (1+ i)))
             (< i end))
      (setq start i)
      (while (aref window (setq i (1+ i))))
      (while (aref other-window j)
        (setq j (1+ j)))
      (while (progn
               (setq run (- i start))
               (while (and (> start 1)
                           (= (aref codes (+ base start -1))
                              (aref codes (+ base i -1))))
                 (aset window (setq start (1- start)) t)
                 (aset window (setq i (1- i)) nil)
                 (while (aref window (1- start))
                   (setq start (1- start)))
                 (while (aref other-window (setq j (1- j)))))
               (setq corresponding (if (aref other-window (1- j)) i end))
               (while (and (/= i end)
                           (= (aref codes (+ base start))
                              (aref codes (+ base i))))
                 (aset window start nil)
                 (setq start (1+ start))
                 (aset window i t)
                 (setq i (1+ i))
                 (while (aref window i)
                   (setq i (1+ i)))
                 (while (aref other-window (setq j (1+ j)))
                   (setq corresponding i)))
               (/= run (- i start))))
      (while (< corresponding i)
        (aset window (setq start (1- start)) t)
        (aset window (setq i (1- i)) nil)
        (while (aref other-window (setq j (1- j))))))
    (dotimes (k (- to from))
      (aset changed (+ from k) (aref window (1+ k))))))

(defun agent-shell-line-diff--steps (changes)
  "Return CHANGES, from `agent-shell-line-diff--changes', as a list of steps.

Steps are (OP I J), in order: OP is `=' for old line I kept as new line
J, `-' for old line I removed and `+' for new line J added, I and J
counting the lines before.  As in diff, a run lists its removals first."
  (let ((old-changed (car changes))
        (new-changed (cdr changes))
        (i 0)
        (j 0)
        (steps nil))
    (while (or (< i (length old-changed))
               (< j (length new-changed)))
      (cond ((and (< i (length old-changed)) (aref old-changed i))
             (push (list '- i j) steps)
             (setq i (1+ i)))
            ((and (< j (length new-changed)) (aref new-changed j))
             (push (list '+ i j) steps)
             (setq j (1+ j)))
            (t
             (push (list '= i j) steps)
             (setq i (1+ i)
                   j (1+ j)))))
    (nreverse steps)))

(cl-defun agent-shell-line-diff--format-hunks (&key old-lines new-lines steps context)
  "Return STEPS as unified hunks, with CONTEXT lines around the changes.

OLD-LINES and NEW-LINES are the lines STEPS index."
  (let ((steps (vconcat steps))
        (first nil)
        (last nil)
        (hunks nil))
    (dotimes (k (length steps))
      (unless (eq (car (aref steps k)) '=)
        ;; Changes share a hunk when at most 2 * CONTEXT kept lines part
        ;; them.
        (when (and last (> (- k last 1) (* 2 context)))
          (push (cons first last) hunks)
          (setq first nil))
        (setq first (or first k)
              last k)))
    (when last
      (push (cons first last) hunks))
    (mapconcat
     (lambda (hunk)
       (let ((in-hunk (seq-subseq steps
                                  (max 0 (- (car hunk) context))
                                  (min (length steps) (+ (cdr hunk) context 1)))))
         (concat
          (format "@@ -%s +%s @@\n"
                  (agent-shell-line-diff--format-range
                   (nth 1 (aref in-hunk 0))
                   (seq-count (lambda (step) (memq (car step) '(= -))) in-hunk))
                  (agent-shell-line-diff--format-range
                   (nth 2 (aref in-hunk 0))
                   (seq-count (lambda (step) (memq (car step) '(= +))) in-hunk)))
          (mapconcat
           (lambda (step)
             (let ((line (if (eq (car step) '+)
                             (aref new-lines (nth 2 step))
                           (aref old-lines (nth 1 step)))))
               (concat (pcase (car step) ('= " ") ('- "-") ('+ "+"))
                       (if (consp line)
                           (concat (car line) "\n\\ No newline at end of file\n")
                         (concat line "\n")))))
           in-hunk ""))))
     (nreverse hunks) "")))

(defun agent-shell-line-diff--format-range (start count)
  "Return a hunk's range of COUNT lines after the first START, as diff prints it.

For example, START 4 and COUNT 3 => \"5,3\", COUNT 1 => \"5\" and
COUNT 0 => \"4,0\"."
  (pcase count
    (0 (format "%d,0" start))
    (1 (format "%d" (1+ start)))
    (_ (format "%d,%d" (1+ start) count))))

(provide 'agent-shell-line-diff)

;;; agent-shell-line-diff.el ends here
