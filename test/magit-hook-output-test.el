;;; magit-hook-output-test.el --- Tests of magit-hook-output -*- lexical-binding: t -*-

;;; Code:

(require 'ert)
(require 'magit-hook-output)

(defmacro magit-hook-output-test--fresh (&rest body)
  "Run BODY with no rows drawn yet."
  (declare (indent 0))
  `(let ((magit-hook-output--screen nil)
         (magit-hook-output--row 0)
         (magit-hook-output--column 0)
         (magit-hook-output--pending "")
         (magit-hook-output--sync nil)
         (magit-hook-output--manager nil))
     ,@body))

(defun magit-hook-output-test--rows ()
  (mapcar #'substring-no-properties (magit-hook-output--render)))

(ert-deftest magit-hook-output-test-redraw-in-place ()
  "A redraw moves up over its rows and erases them, inside a synchronized update, split anywhere."
  (magit-hook-output-test--fresh
    (magit-hook-output--feed "a\nb\n\e[?2026h\e[2A\e[Kx\n\e")
    (should magit-hook-output--sync)
    (magit-hook-output--feed "[Ky\n\e[?2026l")
    (should-not magit-hook-output--sync)
    (should (equal (magit-hook-output-test--rows) '("x" "y")))))

(ert-deftest magit-hook-output-test-carriage-return ()
  (magit-hook-output-test--fresh
    (magit-hook-output--feed "50%\r100%\r\ndone\n")
    (should (equal (magit-hook-output-test--rows) '("100%" "done")))))

(defconst magit-hook-output-test--hk-pipe
  '("  files - Fetching git status"
    "  files - Fetching staged files (2 files)"
    "✔ files - Fetching staged files (2 files)"
    "❯ fail_c"
    "❯ slow_a"
    "  fail_c – 2 files –  – sleep 1; exit 1"
    "  slow_a – 2 files –  – sleep 1; echo a-done"
    "  slow_a – a-done"
    "✗ fail_c"
    "✔ slow_a"
    "✗ fail_c – ERROR"
    ""
    "fail_c stderr:"
    "c-fail")
  "Rows that hk 2.14 printed through a pipe for a commit whose step fail_c failed.")

(ert-deftest magit-hook-output-test-fold-hk ()
  "Through a pipe, hk's rows fold into a row for each step, and its report after them stays."
  (should (equal (mapcar #'substring-no-properties (magit-hook-output-fold-hk magit-hook-output-test--hk-pipe))
                 '("✔ files – Fetching staged files (2 files)"
                   "✗ fail_c – ERROR"
                   "✔ slow_a"
                   ""
                   "fail_c stderr:"
                   "c-fail"))))

(ert-deftest magit-hook-output-test-fold-hk-faces ()
  (let ((rows (magit-hook-output-fold-hk magit-hook-output-test--hk-pipe)))
    (should (eq (get-text-property 0 'face (nth 1 rows)) 'magit-hook-output-failure))
    (should (eq (get-text-property 0 'face (nth 2 rows)) 'magit-hook-output-success))))

(ert-deftest magit-hook-output-test-detect ()
  "The hook manager is found from the repository's hook configuration."
  (skip-unless (executable-find "git"))
  (let ((default-directory (file-name-as-directory (make-temp-file "magit-hook-output" t)))
        ;; Hooks that the user's or the system's configuration names would be found too
        (process-environment (append '("GIT_CONFIG_GLOBAL=/dev/null" "GIT_CONFIG_NOSYSTEM=1") process-environment)))
    (should (eq 0 (call-process "git" nil nil nil "init" "-q")))
    (should-not (magit-hook-output--detect))
    ;; A hook of another event is not the commit's
    (should (eq 0 (call-process "git" nil nil nil "config" "hook.hk-pre-push.command" "hk run pre-push --from-hook")))
    (should (eq 0 (call-process "git" nil nil nil "config" "hook.hk-pre-push.event" "pre-push")))
    (should-not (magit-hook-output--detect))
    (should (eq 0 (call-process "git" nil nil nil "config" "hook.hk-pre-commit.command"
                                "hk run pre-commit --from-hook")))
    (should (eq 0 (call-process "git" nil nil nil "config" "hook.hk-pre-commit.event" "pre-commit")))
    (should (eq (car (magit-hook-output--detect)) 'hk))))

(ert-deftest magit-hook-output-test-band-in-the-middle ()
  "The band's middle is at the window's middle, and the band never leaves the window."
  (let ((window '(:parent-window-left 40 :parent-window-top 100 :parent-window-height 30)))
    (should (equal (magit-hook-output--poshandler `(,@window :posframe-height 6)) '(40 . 112)))
    (should (equal (magit-hook-output--poshandler `(,@window :posframe-height 50)) '(40 . 100)))
    (let ((magit-hook-output-center 0.9))
      (should (equal (magit-hook-output--poshandler `(,@window :posframe-height 10)) '(40 . 120))))))

(ert-deftest magit-hook-output-test-terminal ()
  "Erasing, carriage returns, and moving the cursor work as on a terminal."
  (dolist (case '(("Progress 30%\rProgress 60%\e[K\n" "Progress 60%")
                  ("abc\rX\n" "Xbc")
                  ("a\nb\nc\n\e[2A\rB\e[2B\r" "a" "B" "c")
                  ("ab\e[6Gx\n" "ab   x")
                  ("abcdef\e[3D\e[1K\n" "    ef")
                  ("one\ntwo\nthree\e[2A\e[J\n" "one")
                  ("a\e[2Cb\e[1Dc\n" "a  c")
                  ("one\ntwo\nthree\e[A\e[1J\n" "" "      " "three")
                  ("ab\bX\n" "aX")
                  ("old\n\e[H\e[2Jnew\n" "new")
                  ("abc\e7\rX\e8Y\n" "XbcY")
                  ("\e(Bplain \e]8;;https://example.com\e\\link\e]8;;\e\\\n" "plain link")
                  ("\u65e5\u672c\rab\n" "ab\u672c")
                  ("\u65e5\u672c\e[5Gx\n" "\u65e5\u672cx")))
    (magit-hook-output-test--fresh
      (magit-hook-output--feed (car case))
      (should (equal (magit-hook-output-test--rows) (cdr case))))))

(ert-deftest magit-hook-output-test-colors ()
  "Colors show as faces, which the band's buffer shows without font-lock, and take no column."
  (magit-hook-output-test--fresh
    (magit-hook-output--feed "\e[31mred\e[0m plain\rR\n")
    (let ((row (car (magit-hook-output--render))))
      (should (equal (substring-no-properties row) "Red plain"))
      (should (get-text-property 1 'face row)))))

(defun magit-hook-output-test--red (string)
  "The characters of the rendered STRING that show in red, as a string with the others as dots."
  (magit-hook-output-test--fresh
    (let ((magit-hook-output--pen ""))
      (magit-hook-output--feed string)
      (mapconcat (lambda (row)
                   (apply #'string (seq-map-indexed
                                    (lambda (char i)
                                      (let ((face (get-text-property i 'face row)))
                                        (if (and face (string-search "red" (format "%S" face))) char ?.)))
                                    row)))
                 (magit-hook-output--render) "\n"))))

(ert-deftest magit-hook-output-test-pen ()
  "Text takes the colors in effect when it is written, as on a terminal, whatever is written over or erased."
  (dolist (case '(("ab\e[31mcd\e[0m\rXY\n" "..cd")
                  ("\e[31mred\e[0m plain\rXXXXX\n" ".........")
                  ("\e[31mabcdef\e[3D\e[1K\e[0m\n" "....ef")
                  ("\e[31mline1\nline2\e[0m\n" "line1\nline2")
                  ("\e[31mfoo\e[2K\rbar\e[0m\n" "bar")
                  ("abc\r\e[31m\n" "...")))
    (should (equal (magit-hook-output-test--red (car case)) (cadr case)))))

(ert-deftest magit-hook-output-test-editor-line ()
  "The output before the sleeping editor's line stays, and the line ends the watch even when it comes split."
  (cl-letf (((symbol-function 'magit-hook-output-hide) #'ignore)
            ((symbol-function 'magit-hook-output--show) #'ignore))
    (dolist (chunks '(("check 1\ncheck 2\nWITH-EDITOR: 1 OPEN /tmp/x IN /tmp\n")
                      ("check 1\ncheck 2\nWITH-EDI" "TOR: 1 OPEN /tmp/x IN /tmp\n")))
      (magit-hook-output-test--fresh
        (let ((process (start-process "magit-hook-output-test" nil "cat")))
          (unwind-protect
              (progn
                (process-put process 'magit-hook-output t)
                (dolist (chunk chunks)
                  (magit-hook-output--output process chunk))
                (should-not (process-get process 'magit-hook-output))
                (should (equal (magit-hook-output-test--rows) '("check 1" "check 2"))))
            (delete-process process)))))))

(ert-deftest magit-hook-output-test-band-without-posframe ()
  "Without posframe, as on a terminal, the band goes over the middle of the commit's window, and hiding removes it."
  (cl-letf (((symbol-function 'magit-hook-output--posframe-p) #'ignore))
    (let ((magit-hook-output--width 0)
          (magit-hook-output-center 0.5))
      (save-window-excursion
        (delete-other-windows)
        (with-temp-buffer
          (insert "line1\nline2\nline3")
          (let ((window (split-window nil nil 'below)))
            (set-window-buffer window (current-buffer))
            (set-window-start window (point-min))
            (setq magit-hook-output--window window)
            (magit-hook-output--show-band '("check 1" "check 2"))
            (let* ((band (overlay-get magit-hook-output--overlay 'before-string))
                   (lines (split-string band "\n"))
                   ;; The text's first two lines are above, the band's title then rows start the third
                   (row (+ 2 (seq-position lines "check 1" (lambda (line row) (string-search row line))))))
              (should (eq (overlay-get magit-hook-output--overlay 'window) window))
              (should (<= (abs (- row (/ (window-body-height window) 2))) 2)))
            (magit-hook-output-hide)
            (should-not magit-hook-output--overlay)))))))

;;; magit-hook-output-test.el ends here
