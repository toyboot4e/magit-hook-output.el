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
    (should (eq 0 (call-process "git" nil nil nil "config" "hook.hk-pre-commit.command"
                                "hk run pre-commit --from-hook")))
    (should (eq (car (magit-hook-output--detect)) 'hk))))

(ert-deftest magit-hook-output-test-band-in-the-middle ()
  "The band's middle is at the frame's middle, and its top never above the frame's."
  (should (equal (magit-hook-output--poshandler '(:parent-frame-height 30 :posframe-height 6)) '(0 . 12)))
  (should (equal (magit-hook-output--poshandler '(:parent-frame-height 10 :posframe-height 30)) '(0 . 0))))

(ert-deftest magit-hook-output-test-terminal ()
  "Erasing, carriage returns, and moving the cursor work as on a terminal."
  (dolist (case '(("Progress 30%\rProgress 60%\e[K\n" "Progress 60%")
                  ("abc\rX\n" "Xbc")
                  ("a\nb\nc\n\e[2A\rB\e[2B\r" "a" "B" "c")
                  ("ab\e[6Gx\n" "ab   x")
                  ("abcdef\e[3D\e[1K\n" "    ef")
                  ("one\ntwo\nthree\e[2A\e[J\n" "one")
                  ("a\e[2Cb\e[1Dc\n" "a  c")))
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

;;; magit-hook-output-test.el ends here
