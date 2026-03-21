;;; vundo-test.el --- Tests for vundo  -*- lexical-binding: t; -*-

;; Author: Yuan Fu <casouri@gmail.com>

;;; This file is NOT part of GNU Emacs

;;; Commentary:

;;; Code:

(require 'ert)
(require 'vundo)
(require 'vundo-diff)
(require 'subr-x)
(require 'cl-lib)

(ert-deftest vundo-test--mod-list ()
  "Tests for mod-list generation and incremental extension."
  (let* ((ul3 '(m3 m2 m1))
         (ul6 (append '(m6 m5 m4 nil) ul3))
         (ul9 (append '(m9 m8 m7 nil) ul6))
         (ml6 (vundo--mod-list-from ul6 7 nil))
         (ml9 (vundo--mod-list-from ul9 4 ml6)))
    (should (equal (mapcar #'vundo-m-undo-list ml6)
                   (list nil ul3 ul6)))
    (should (equal (mapcar #'vundo-m-undo-list ml9)
                   (list nil ul3 ul6 ul9)))

    (let ((ht6 (vundo--update-mapping ml6 nil 0)))
      (should (eq (gethash ul3 ht6) (aref ml6 1)))
      (should (eq (gethash ul6 ht6) (aref ml6 2)))

      (let ((ht9 (vundo--update-mapping ml9 ht6 3)))
        (should (eq (gethash ul9 ht9) (aref ml9 3))))

      (should (equal (mapcar #'vundo-m-idx ml9)
                     '(0 1 2 3))))))

(ert-deftest vundo-test--position-only-p ()
  "Tests for ‘vundo--position-only-p’."
  (let* ((ul1 '(9 nil 8 nil 7 nil))
         (ul2 '(9 nil 8 stuff nil 7 nil)))
    (should (vundo--position-only-p ul1))
    (should (vundo--position-only-p (nthcdr 2 ul1)))
    (should (vundo--position-only-p (nthcdr 4 ul1)))
    (should (vundo--position-only-p (last ul1)))

    (should (vundo--position-only-p ul2))
    (should (not (vundo--position-only-p (nthcdr 2 ul2))))
    (should (vundo--position-only-p (nthcdr 5 ul2)))))

(ert-deftest vundo-test--skip-position-only ()
  "Tests for skipping position-only records."
  (let* ((ul2 '(stuff nil 9 nil 8 stuff nil 7 nil)))
    (should (equal (length (vundo--mod-list-from ul2))
                   3))))

(defsubst vundo-test--buf-str-np ()
  "(buffer-substring-no-properties (point-min) (point-max))."
  (buffer-substring-no-properties
   (point-min) (point-max)))

(defsubst vundo-test--current-idx ()
  "(vundo-m-idx (vundo--current-node vundo--prev-mod-list))."
  (vundo-m-idx (vundo--current-node vundo--prev-mod-list)))

(defsubst vundo-test--last-idx ()
  "(vundo-m-idx (car (last vundo--prev-mod-list)))."
  (vundo-m-idx (aref vundo--prev-mod-list (1- (length vundo--prev-mod-list)))))

(defmacro vundo-test--setup (&rest body)
  "Setup and evaluate BODY."
  `(with-temp-buffer
     (buffer-enable-undo)
     (let ((vundo-glyph-alist vundo-unicode-symbols))
       ,@body)))

(ert-deftest vundo-test--1 ()
  "Tests for simple movements.
Tests backward/forward, previous/next, undo list trimming."
  (vundo-test--setup
   (insert "a")
   (undo-boundary)
   (undo)
   (undo-boundary)
   (insert "a")
   (undo-boundary)

   (with-current-buffer (vundo-1 (current-buffer))
     (should (equal (vundo-test--buf-str-np)
                    "○──○\n└──○"))
     (should (eq (vundo-test--current-idx) 3))

     (vundo-next 1)
     (should (eq (vundo-test--current-idx) 1))

     (vundo-backward 1)
     (should (eq (vundo-test--current-idx) 0))

     (vundo-forward 1)
     (should (eq (vundo-test--current-idx) 3))

     (dotimes (_ 20)
       (vundo-backward 1)
       (vundo-forward 1))
     (should (eq (length vundo--prev-mod-list) 4))

     (dotimes (_ 20)
       (vundo-next 1)
       (vundo-previous 1))
     (should (eq (length vundo--prev-mod-list) 4)))))

(defun vundo--file-content (file)
  "Return the content of FILE as a string."
  (with-temp-buffer
    (insert-file-contents file)
    (vundo-test--buf-str-np)))

(defvar vundo--test-directory
  (or (and load-file-name
           (file-name-directory load-file-name))
      default-directory)
  "Path to test directory under project root.")

(defun vundo--test-file (file)
  "Return the content of FILE under test directory.
Sans ending newline."
  (string-trim (vundo--file-content
                (expand-file-name file vundo--test-directory))
               "\n"))

(defun vundo-test--insert (&rest strings)
  "Insert STRINGS, delimit them with (undo-boundary)."
  (let ((inhibit-read-only t))
    (dolist (str strings)
      (insert str)
      (undo-boundary))))

(defun vundo-test--exec (cmds)
  "Run commands in CMDS like interactive commands."
  (dolist (cmd cmds)
    (setq last-command this-command)
    (setq this-command cmd)
    (run-hooks 'pre-command-hook)
    (command-execute cmd)
    (run-hooks 'post-command-hook)
    (undo-boundary)))

(ert-deftest vundo-test--2 ()
  "This tests high trees (100 nodes tall)."
  (vundo-test--setup
   (dotimes (_ 100)
     (vundo-test--insert "a"))
   (with-current-buffer (vundo-1 (current-buffer))
     (vundo-backward 50))
   (dotimes (_ 50)
     (vundo-test--insert "a"))

   (with-current-buffer (vundo-1 (current-buffer))
     (should (equal (vundo-test--buf-str-np)
                    (vundo--test-file "test-2.txt")))
     (should (eq (vundo-test--last-idx) 200))

     (vundo-backward 50)
     (should (eq (vundo-test--last-idx) 250))

     (vundo-forward 1)
     (vundo-next 1)
     (should (eq (vundo--get-node-at-point)
                 (aref vundo--prev-mod-list 51)))

     (dotimes (_ 20)
       (vundo-previous 1)
       (vundo-next 1))
     (should (eq (vundo--get-node-at-point)
                 (aref vundo--prev-mod-list 51)))

     (dotimes (_ 20)
       (vundo-forward 49)
       (vundo-backward 49))
     (should (eq (vundo--get-node-at-point)
                 (aref vundo--prev-mod-list 51))))))

(ert-deftest vundo-test--3 ()
  "This tests regional undos."
  ;; Emacs do weird things with region and mark in batch mode. Not
  ;; sure the reason, but in batch mode the first undo we perform is
  ;; not regional, and the test will fail.
  (ert--skip-unless (not noninteractive))
  (vundo-test--setup
   (vundo-test--insert "a" "b" "c" "d" "e")
   ;; Undo in region that covers "ab".
   (vundo-test--exec '(move-beginning-of-line
                       push-mark-command
                       forward-char
                       forward-char
                       undo))
   (should (equal (vundo-test--buf-str-np) "acde"))
   ;; The regional undo should create a new node.
   (with-current-buffer (vundo-1 (current-buffer))
     (should (equal (vundo-test--buf-str-np)
                    "○──○──○──○──○──○──○"))
     (vundo-backward 1))
   (should (equal (vundo-test--buf-str-np) "abcde"))

   (vundo-test--exec '(move-end-of-line))
   (vundo-test--insert "f" "g" "h")
   (with-current-buffer (vundo-1 (current-buffer))
     (should (eq (vundo-test--current-idx) 10)))))

(defun vundo-test--count (string buffer)
  "Return the count of STRING in BUFFER."
  (with-current-buffer buffer
    (goto-char (point-min))
    (let ((count 0))
      (while (search-forward string nil t)
        (cl-incf count))
      count)))

(ert-deftest vundo-test--4 ()
  "This tests large buffers."
  (vundo-test--setup
   (let ((undo-limit most-positive-fixnum)
         (undo-strong-limit most-positive-fixnum)
         (inhibit-read-only t))
     (dotimes (_1 100)
       (dotimes (_2 5000)
         ;; Not DRY, but I like to write it.
         (insert "TANK!THE!BEST!"))
       (insert "\n")
       (undo-boundary))
     (should (eq (vundo-test--count
                  "TANK!THE!BEST!" (current-buffer))
                 500000))
     (with-current-buffer (vundo-1 (current-buffer))
       (should (eq (length vundo--prev-mod-list) 101))
       (dotimes (_ 50)
         (vundo-backward 1)))
     ;; Test if the buffer content is as expected.
     (should (eq (vundo-test--count
                  "TANK!THE!BEST!" (current-buffer))
                 250000))
     ;; Create a new branch
     (dotimes (_1 50)
       (dotimes (_2 5000)
         (insert "WO QUI NON COIN"))
       (insert "\n")
       (undo-boundary))
     ;; Go back to the tip of the original branch.
     (with-current-buffer (vundo-1 (current-buffer))
       (should (eq (length vundo--prev-mod-list) 201))
       (dotimes (_ 49)
         (vundo-backward 1))
       (vundo-next 1)
       (dotimes (_ 50)
         (vundo-forward 1)))
     ;; And check if the buffer content is as expected.
     (should (eq (vundo-test--count
                  "TANK!THE!BEST!" (current-buffer))
                 500000)))
   (garbage-collect)))

(ert-deftest vundo-test--goto-last-saved-refresh ()
  "On stale vundo buffers, goto-last-saved should just refresh."
  (vundo-test--setup
   (insert "A") (undo-boundary)
   (push (cons t (current-time)) buffer-undo-list) (undo-boundary)
   (insert "B") (undo-boundary)
   (with-current-buffer (vundo-1 (current-buffer))
     (with-current-buffer vundo--orig-buffer
       (goto-char (point-max))
       (insert "C")
       (undo-boundary))
     (should (equal (vundo-goto-last-saved 1) "Refresh")))))

(ert-deftest vundo-test--region-diff-does-not-refresh ()
  "vundo-diff should not trigger a refresh in a clean region session."
  (vundo-test--setup
   (let ((vundo-use-region-undo t))
     (insert "A")
     (undo-boundary)
     (insert "B")
     (undo-boundary)
     (let ((beg (point-min))
           (end (1+ (point-min))))
       (with-current-buffer (vundo-1 (current-buffer) (cons beg end))
         (should (not (equal (vundo-diff) "Refresh"))))))))

(ert-deftest vundo-test--diff-refresh-stale-marked-node ()
  "`vundo-diff' should refresh and not produce a diff on stale vundo buffer."
  (vundo-test--setup
   (insert "A") (undo-boundary)
   (insert "B") (undo-boundary)
   (with-current-buffer (vundo-1 (current-buffer))
     (let* ((oname (buffer-name vundo--orig-buffer))
            (diff-buf-name (concat "*vundo-diff-" oname "*")))
       ;; Mark tip (B), move back to (A).
       (vundo-diff-mark)
       (vundo-backward 1)
       ;; Make vundo buffer stale.
       (with-current-buffer vundo--orig-buffer
         (push (cons t (current-time)) buffer-undo-list))
       ;; Ensure we start clean.
       (when-let ((buf (get-buffer diff-buf-name)))
         (kill-buffer buf))
       (should-not (get-buffer diff-buf-name))
       ;; Make sure entire command is skipped after refresh.
       (should (equal (vundo-diff) "Refresh"))
       (should-not (get-buffer diff-buf-name))))))

(ert-deftest vundo-test--diff-stale-marked-node-no-possible-route ()
  "`vundo-diff' should tolerate stale marked nodes."
  (vundo-test--setup
   (insert "A") (undo-boundary)
   (insert "B") (undo-boundary)
   (with-current-buffer (vundo-1 (current-buffer))
     ;; Make vundo buffer stale by editing the original buffer.
     (with-current-buffer vundo--orig-buffer
       (let ((inhibit-read-only t))
         (setq-local buffer-read-only nil)
         (goto-char (point-max))
         (insert "C")
         (undo-boundary)))
     ;; Mark while stale.
     (vundo-diff-mark)
     ;; Run a normal vundo command to trigger refresh.
     (should (equal (vundo-backward 1) "Refresh"))
     ;; Should not error.  Regression test -- previously,
     ;; vundo signalled (error "No possible route").
     (should-not (condition-case err
                     (progn (vundo-diff) nil)
                   (error err))))))

;;; Region-specific tests

(defsubst vundo-test--orig-str ()
  "(buffer-substring-no-properties (point-min) (point-max)) for orig buffer."
  (with-current-buffer vundo--orig-buffer
    (buffer-substring-no-properties (point-min) (point-max))))

(defconst vundo-test--region-base-text
  "0123456789\nABCDEFGHIJ\nklmnopqrst\n"
  "Shared starting text for region selective-undo regression scenarios.")

(defconst vundo-test--region-step-match-edits
  '((:choice 0 :beg 12 :str "g")
    (:choice 2 :beg 15)
    (:choice 3 :beg 11 :end 16 :str "quv")
    (:choice 0 :beg 3 :str "w")
    (:choice 4)
    (:choice 3 :beg 14 :end 16 :str "cs")
    (:choice 4))
  "Small human-readable selective-undo roundtrip scenario.")

(defconst vundo-test--region-seed-26-edits
  '((:choice 0 :beg 28 :end 33 :str "sgpjks")
    (:choice 0 :beg 11 :end 14 :str "cdjcxx")
    (:choice 0 :beg 36 :end 36 :str "zatib")
    (:choice 0 :beg 54 :end 56 :str "hmviqf")
    (:choice 4)
    (:choice 4)
    (:choice 3 :beg 51 :end 56 :str "dwvtxy")
    (:choice 4)
    (:choice 5)
    (:choice 2 :beg 31)
    (:choice 4)
    (:choice 4)
    (:choice 4)
    (:choice 1 :beg 40 :end 43)
    (:choice 1 :beg 7 :end 12)
    (:choice 2 :beg 22)
    (:choice 4)
    (:choice 2 :beg 29)
    (:choice 0 :beg 2 :end 4 :str "biqn")
    (:choice 5)
    (:choice 1 :beg 58 :end 61)
    (:choice 0 :beg 12 :end 16 :str "wysdwj")
    (:choice 1 :beg 58 :end 61)
    (:choice 4)
    (:choice 4))
  "Delta-debugged fuzzer scenario for region redo roundtrip.")

(defun vundo-test--region-init-buffer (buf)
  "Initialize BUF for region regression scenarios."
  (with-current-buffer buf
    (erase-buffer)
    (buffer-enable-undo)
    (setq-local transient-mark-mode t)
    (insert vundo-test--region-base-text)
    (undo-boundary)
    ;; Live markers keep marker-adjustment entries visible in undo history.
    (setq-local vundo--tmp-markers
                (list (copy-marker 1)
                      (copy-marker 5)
                      (copy-marker (point-max) t)))))

(defun vundo-test--apply-region-edit (edit)
  "Apply one regression EDIT to the current buffer."
  (let* ((choice (plist-get edit :choice))
         (beg (plist-get edit :beg))
         (end (plist-get edit :end))
         (str (plist-get edit :str))
         (inhibit-read-only t))
    (pcase choice
      (0 (goto-char beg) (insert str))
      (1 (when (< beg end) (delete-region beg end)))
      (2 (goto-char beg) (insert "\n"))
      (3 (when (< beg end)
           (goto-char beg)
           (delete-region beg end)
           (insert str)))
      (4 (goto-char (point-min)) (insert "X"))
      (5 (goto-char (point-max)) (insert "Y"))
      (_ (error "Unknown repro edit :choice %S" choice)))
    (undo-boundary)))

(defun vundo-test--prepare-region-buffers (orig baseline edits)
  "Initialize ORIG and BASELINE, then apply EDITS to both buffers."
  (dolist (buf (list orig baseline))
    (vundo-test--region-init-buffer buf))
  (dolist (edit edits)
    (dolist (buf (list orig baseline))
      (with-current-buffer buf
        (vundo-test--apply-region-edit edit)))))

(defun vundo-test--emacs-region-undo-states (buffer beg end)
  "Return a list of buffer states for region undo in BUFFER.
Each element is the buffer string after one selective undo step in region
BEG..END, skipping position-only records."
  (with-current-buffer buffer
    (let ((pending-undo-list nil)
          (undo-in-region t)
          (undo-in-progress t)
          states)
      (undo-start beg end)
      (setq pending-undo-list (vundo--sans-nil pending-undo-list))
      (while (and (consp pending-undo-list) (car pending-undo-list))
        (while (and (consp pending-undo-list)
                    (car pending-undo-list)
                    (vundo--position-only-p pending-undo-list))
          (setq pending-undo-list
                (vundo--region-skip-to-next-record pending-undo-list)))
        (when (and (consp pending-undo-list) (car pending-undo-list))
          (setq pending-undo-list (primitive-undo 1 pending-undo-list))
          (when (null pending-undo-list)
            (setq pending-undo-list t))
          (push (vundo-test--buf-str-np) states)))
      (nreverse states))))

(defun vundo-test--region-expected-states (baseline region)
  "Return expected selective-undo states for BASELINE in REGION."
  (let ((beg (car region))
        (end (cdr region)))
    (vconcat
     (list (with-current-buffer baseline (vundo-test--buf-str-np)))
     (vundo-test--emacs-region-undo-states baseline beg end))))

(defun vundo-test--assert-region-state (session max expected orig ctx)
  "Assert SESSION's current state matches EXPECTED for ORIG.
MAX is the session's maximum step index; CTX labels the assertion."
  (let* ((cur-step (vundo--region-session-step session))
         (idx (- max cur-step))
         (want (aref expected idx))
         (got (with-current-buffer orig
                (vundo-test--buf-str-np))))
    (ert-info ((format "assert %s step=%d idx=%d" ctx cur-step idx))
      (should (equal got want)))))

(ert-deftest vundo-test--region-diff-does-not-corrupt-buffer ()
  "`vundo-diff' in region mode should not mutate the original buffer."
  (vundo-test--setup
   (let ((inhibit-message t)
         (vundo-use-region-undo t))
     (insert "abc\ndef\nghi\n")
     (undo-boundary)
     ;; Deterministic edit sequence; positions are relative to the
     ;; current buffer content at each step.
     (goto-char 7) (insert "\n") (undo-boundary)
     (delete-region 6 7) (undo-boundary)
     (delete-region 7 9) (undo-boundary)
     (delete-region 1 3) (undo-boundary)
     (let* ((orig (current-buffer))
            (region (cons 3 4))
            (tip (vundo-test--buf-str-np))
            (diff-buf-name (concat "*vundo-diff-" (buffer-name orig) "*"))
            (vundo-buf (with-current-buffer orig (vundo-1 orig region))))
       (unwind-protect
           (with-current-buffer vundo-buf
             (should vundo--region-session)
             (vundo-diff-unmark)
             (vundo-diff-mark)
             (vundo-backward 2)
             (let* ((before (with-current-buffer orig (vundo-test--buf-str-np)))
                    (current-node (vundo--current-node vundo--prev-mod-list))
                    (marked-node vundo-diff--marked-node))
               ;; Mirror the diff's "snapshot dance": temporarily visit
               ;; MARKED then return to CURRENT.  Neither should corrupt ORIG.
               (vundo--goto-node marked-node 'no-trim)
               (should (equal (with-current-buffer orig (vundo-test--buf-str-np))
                              tip))
               (vundo--goto-node current-node)
               (should (equal (with-current-buffer orig (vundo-test--buf-str-np))
                              before))
               (vundo-diff)
               (should (equal (with-current-buffer orig (vundo-test--buf-str-np))
                              before))))
         (when (buffer-live-p (get-buffer diff-buf-name))
           (kill-buffer diff-buf-name))
         (when (buffer-live-p vundo-buf)
           (kill-buffer vundo-buf)))))))

(ert-deftest vundo-test--region-session-does-not-leak-undo-state ()
  "Starting a region session should not leak undo internals globally.

`undo-start' uses global variables like `pending-undo-list'.  Vundo should
bind them so creating a region session doesn't affect subsequent undo/redo
behavior in unrelated buffers."
  (vundo-test--setup
   (let ((vundo-use-region-undo t))
     (insert "abc\ndef\nghi\n")
     (undo-boundary)
     (goto-char 2) (insert "X") (undo-boundary)
     (let* ((region (cons 1 2))
            (old-pending pending-undo-list)
            (old-in-progress undo-in-progress)
            (old-in-region undo-in-region)
            (vundo-buf (vundo-1 (current-buffer) region)))
       (unwind-protect
           (with-current-buffer vundo-buf
             (should vundo--region-session)
             (should (eq pending-undo-list old-pending))
             (should (eq undo-in-progress old-in-progress))
             (should (eq undo-in-region old-in-region)))
         (when (buffer-live-p vundo-buf)
           (kill-buffer vundo-buf)))))))

(ert-deftest vundo-test--region-step-matches-selective-undo ()
  "Region stepping should match Emacs selective undo semantics.

Regression: some selective region undo steps insert text but don't create redo
records in `buffer-undo-list'.  Vundo must still be able to redo those steps."
  (vundo-test--setup
   (let ((inhibit-message t)
         (vundo-use-region-undo t)
         (region (cons 17 22)))
     (clrhash undo-equiv-table)
     (let ((orig (current-buffer))
           (baseline (generate-new-buffer " *vundo-test-baseline*")))
       (unwind-protect
           (progn
             (vundo-test--prepare-region-buffers
              orig baseline vundo-test--region-step-match-edits)
             (let* ((expected
                     (vundo-test--region-expected-states baseline region))
                    (vundo-buf (with-current-buffer orig (vundo-1 orig region))))
               (unwind-protect
                   (with-current-buffer vundo-buf
                     (should vundo--region-session)
                     (let* ((session vundo--region-session)
                            (max (vundo--region-max-step session)))
                       (should (= max (1- (length expected))))
                       ;; Small human-readable scenario: jump to root, then redo.
                       (vundo-backward 5)
                       (vundo-test--assert-region-state
                        session max expected orig 'after-backward)
                       (vundo-forward 3)
                       (vundo-test--assert-region-state
                        session max expected orig 'after-forward)))
                 (when (buffer-live-p vundo-buf)
                   (kill-buffer vundo-buf)))))
         (when (buffer-live-p baseline)
           (kill-buffer baseline)))))))

(ert-deftest vundo-test--region-redo-mismatch-ddmin-seed-26 ()
  "Deterministic region-mode mismatch found by fuzzer (seed=26, ddmin'd).

After these edits, vundo region undo/redo diverges from Emacs selective undo
semantics (`undo-start' + `primitive-undo')."
  (vundo-test--setup
   (let ((inhibit-message t)
         (vundo-use-region-undo t)
         (region (cons 63 64)))
     (clrhash undo-equiv-table)
     (let ((orig (current-buffer))
           (baseline (generate-new-buffer " *vundo-test-baseline*")))
       (unwind-protect
           (progn
             (vundo-test--prepare-region-buffers
              orig baseline vundo-test--region-seed-26-edits)
             (let* ((expected
                     (vundo-test--region-expected-states baseline region))
                    (vundo-buf (with-current-buffer orig (vundo-1 orig region))))
               (unwind-protect
                   (with-current-buffer vundo-buf
                     (should vundo--region-session)
                     (let* ((session vundo--region-session)
                            (max (vundo--region-max-step session)))
                       (should (= max (1- (length expected))))
                       (vundo-test--assert-region-state
                        session max expected orig 'start)
                       ;; ddmin result: undo three steps, then redo four.
                       (vundo-backward 3)
                       (vundo-test--assert-region-state
                        session max expected orig 'after-backward)
                       (vundo-forward 4)
                       (vundo-test--assert-region-state
                        session max expected orig 'after-forward)))
                 (when (buffer-live-p vundo-buf)
                   (kill-buffer vundo-buf)))))
         (when (buffer-live-p baseline)
           (kill-buffer baseline)))))))

(ert-deftest vundo-test--region-step-undo-redo ()
  "Region session can undo/redo repeatedly."
  (vundo-test--setup
   (let ((vundo-use-region-undo t))
     ;; Insert A, insert some newlines, insert B.
     ;; Then vundo with region covering just \"A\".
     (insert "A")
     (undo-boundary)
     (insert "\n\n")
     (undo-boundary)
     (insert "B")
     (undo-boundary)
     (let ((beg (point-min))
           (end (1+ (point-min))))
       (with-current-buffer (vundo-1 (current-buffer) (cons beg end))
         (should (equal (vundo-test--orig-str) "A\n\nB"))
         (vundo-backward 1)
         (should (equal (vundo-test--orig-str) "\n\nB"))
         (vundo-forward 1)
         (should (equal (vundo-test--orig-str) "A\n\nB"))
         (vundo-backward 1)
         (should (equal (vundo-test--orig-str) "\n\nB"))
         (vundo-forward 1)
         (should (equal (vundo-test--orig-str) "A\n\nB")))))))

(ert-deftest vundo-test--region-multiple-in-region-changes ()
  "Region session can undo/redo multiple distinct region changes."
  (vundo-test--setup
   (let ((vundo-use-region-undo t))
     (insert "A")
     (undo-boundary)
     (insert "B")
     (undo-boundary)
     (insert "X")
     (undo-boundary)
     (let ((beg (point-min))
           (end (+ (point-min) 2)))
       (with-current-buffer (vundo-1 (current-buffer) (cons beg end))
         (should (equal (vundo-test--orig-str) "ABX"))
         (vundo-backward 1)
         (should (equal (vundo-test--orig-str) "AX"))
         (vundo-backward 1)
         (should (equal (vundo-test--orig-str) "X"))
         (vundo-forward 1)
         (should (equal (vundo-test--orig-str) "AX"))
         (vundo-forward 1)
         (should (equal (vundo-test--orig-str) "ABX")))))))

(ert-deftest vundo-test--region-interleaved-out-of-region-edit ()
  "Edits while vundo is open are prevented (like tree mode)."
  (vundo-test--setup
   (let ((vundo-use-region-undo t))
     (insert "A")
     (undo-boundary)
     (insert "\n\n")
     (undo-boundary)
     (insert "B")
     (undo-boundary)
     (let ((beg (point-min))
           (end (1+ (point-min)))
           (orig (current-buffer)))
       (with-current-buffer (vundo-1 orig (cons beg end))
         (vundo-backward 1)
         (should (equal (vundo-test--orig-str) "\n\nB"))
         (should-error
          (with-current-buffer vundo--orig-buffer
            (goto-char (point-max))
            (insert "Z"))
          :type 'buffer-read-only)
         (should (equal (vundo-test--orig-str) "\n\nB")))))))

(ert-deftest vundo-test--region-opt-out ()
  "When `vundo-use-region-undo' is nil, region is ignored entirely."
  (vundo-test--setup
   (let ((vundo-use-region-undo nil))
     (insert "A")
     (undo-boundary)
     (insert "\n\n")
     (undo-boundary)
     (insert "B")
     (undo-boundary)
     (let ((beg (point-min))
           (end (1+ (point-min))))
       (with-current-buffer (vundo-1 (current-buffer) (cons beg end))
         (should (null vundo--region-session))
         ;; In full-buffer mode, the first undo should remove "B"
         ;; (the most recent change), not remove "A".
         (vundo-backward 1)
         (should (equal (with-current-buffer vundo--orig-buffer
                          (buffer-substring-no-properties
                           (point-min) (point-max)))
                        "A\n\n")))))))

(ert-deftest vundo-test--region-narrowed-redo-should-roundtrip ()
  "Round-trip region undo/redo under narrowing without getting stuck.
Regression test for redo failures caused by point-only records in the
redo list when the buffer is narrowed."
  (vundo-test--setup
   (let ((vundo-use-region-undo t))
     (insert "abcdefghij klmnopqrst uvwxyz")
     (undo-boundary)

     (goto-char 13) (insert "X") (undo-boundary)
     (delete-region 9 11) (goto-char 9) (insert "Y") (undo-boundary)
     (delete-region 10 11) (goto-char 10) (insert "Y") (undo-boundary)
     (delete-region 7 9) (undo-boundary)
     (goto-char 18) (insert "X") (undo-boundary)

     (let ((orig (buffer-string)))
       (narrow-to-region 8 17) ; end mid-word
       (let ((region-beg 10)
             (region-end 12))
         (with-current-buffer (vundo-1 (current-buffer) (cons region-beg region-end))
           (should vundo--region-session)
           (let ((steps (vundo--region-max-step vundo--region-session)))
             (should (> steps 0))
             (vundo-backward steps)
             (let ((err (condition-case e
                            (progn (vundo-forward steps) nil)
                          (error e))))
               (should (null err))
               (should (equal (with-current-buffer vundo--orig-buffer
                                (save-restriction (widen) (buffer-string)))
                              orig))))))))))

(ert-deftest vundo-test--region-property-change ()
  "Region mode should undo and redo text-property-only records."
  (vundo-test--setup
   (let ((vundo-use-region-undo t)
         (prop 'vundo-test-prop))
     (insert "abc")
     (undo-boundary)
     (put-text-property 1 2 prop t)
     (undo-boundary)
     (with-current-buffer (vundo-1 (current-buffer) '(1 . 2))
       (should vundo--region-session)
       (should (with-current-buffer vundo--orig-buffer
                 (get-text-property 1 prop)))
       (vundo-backward 1)
       (should-not (with-current-buffer vundo--orig-buffer
                     (get-text-property 1 prop)))
       (vundo-forward 1)
       (should (with-current-buffer vundo--orig-buffer
                 (get-text-property 1 prop)))
       (should (equal (vundo-test--orig-str) "abc"))))))

(defun vundo-test--region-empty-p (session)
  "Return non-nil when SESSION's region markers delimit an empty range."
  (let* ((beg (marker-position (vundo--region-session-beg-marker session)))
         (end (marker-position (vundo--region-session-end-marker session))))
    (>= beg end)))

(ert-deftest vundo-test--region-quit-rolls-back-after-empty ()
  "Quit with rollback restores buffer after region becomes empty."
  (vundo-test--setup
   (let ((vundo-use-region-undo t)
         (vundo-roll-back-on-quit t))
     ;; Seed initial text outside undo history.
     (let ((buffer-undo-list t))
       (insert "AZ"))
     ;; Out-of-region edit.
     (goto-char (point-max))
     (insert "Y")
     (undo-boundary)
     ;; In-region delete and insert of the first character.
     (delete-region 1 2)
     (undo-boundary)
     (goto-char 1)
     (insert "A")
     (undo-boundary)
     (let* ((beg 1)
            (end 2)
            (orig-buf (current-buffer))
            (orig (vundo-test--buf-str-np))
            (vundo-buf (vundo-1 orig-buf (cons beg end))))
       (save-window-excursion
         (let ((win (display-buffer vundo-buf)))
           (select-window win)
           (with-current-buffer vundo-buf
             (let ((session vundo--region-session)
                   (guard 0))
               (while (and (not (vundo-test--region-empty-p session))
                           (< guard 10))
                 (setq guard (1+ guard))
                 (vundo-backward 1))
               (vundo-quit))))
         (should (equal (with-current-buffer orig-buf
                          (vundo-test--buf-str-np))
                        orig)))))))

(ert-deftest vundo-test--region-quit-rolls-back-after-empty-with-redo ()
  "Quit with rollback restores buffer after empty barrier and redo."
  (vundo-test--setup
   (let ((vundo-use-region-undo t)
         (vundo-roll-back-on-quit t))
     ;; Seed initial text outside undo history.
     (let ((buffer-undo-list t))
       (insert "AZ"))
     ;; Out-of-region edit.
     (goto-char (point-max))
     (insert "Y")
     (undo-boundary)
     ;; In-region delete and insert of the first character.
     (delete-region 1 2)
     (undo-boundary)
     (goto-char 1)
     (insert "A")
     (undo-boundary)
     (let* ((beg 1)
            (end 2)
            (orig-buf (current-buffer))
            (orig (vundo-test--buf-str-np))
            (vundo-buf (vundo-1 orig-buf (cons beg end))))
       (save-window-excursion
         (let ((win (display-buffer vundo-buf)))
           (select-window win)
           (with-current-buffer vundo-buf
             (let ((session vundo--region-session)
                   (guard 0))
               (while (and (not (vundo-test--region-empty-p session))
                           (< guard 10))
                 (setq guard (1+ guard))
                 (vundo-backward 1))
               (should (> guard 0))
               (should (vundo-test--region-empty-p session))
               (let ((before (vundo-test--orig-str)))
                 (vundo-forward 1)
                 (should (not (equal (vundo-test--orig-str) before))))
               (vundo-quit))))
         (should (equal (with-current-buffer orig-buf
                          (vundo-test--buf-str-np))
                        orig)))))))

(ert-deftest vundo-test--region-preserves-mark ()
  "Region undo should not clobber the original buffer's mark."
  (vundo-test--setup
   (let ((vundo-use-region-undo t))
     (insert "A")
     (undo-boundary)
     (insert "B")
     (undo-boundary)
     (let* ((beg (point-min))
            (end (1+ (point-min)))
            (orig-buf (current-buffer))
            (orig-mark 2)
            (orig-marker (mark-marker)))
       (set-marker orig-marker orig-mark)
       (setq mark-active t)
       (let ((vundo-buf (vundo-1 orig-buf (cons beg end))))
         (save-window-excursion
           (let ((win (display-buffer vundo-buf)))
             (select-window win)
             (with-current-buffer vundo-buf
               (vundo-backward 1)
               (vundo-quit))))
         (with-current-buffer orig-buf
           (should (= (mark) orig-mark))
           (should mark-active)))))))

(provide 'vundo-test)

;;; vundo-test.el ends here
