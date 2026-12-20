;;; magit-hook-output.el --- Show the output of commit hooks while they run -*- lexical-binding: t -*-

;; Author: toyboot4e
;; SPDX-License-Identifier: CC0-1.0
;; Version: 0.2.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: vc, tools
;; URL: https://github.com/toyboot4e/dotfiles

;;; Commentary:

;; `magit-hook-output-watch' shows the output that the hooks of a running commit print, such as pre-commit's, while they
;; run, in a band across the middle of the commit's window, with posframe, or else over its text.  It closes as the
;; message buffer opens, and stays when the commit fails until the next key.  The output stays in the buffer
;; *magit-hook-output*.
;;
;; The output is drawn as a terminal would, so that a hook manager that redraws its progress in place on a terminal
;; shows that way.  Through a pipe, which Magit may use, a hook manager prints a line for each change instead.
;; `magit-hook-output-managers' tells which one runs from the repository's hook configuration, and folds its lines back
;; into one row for each step.  It knows hk's.
;;
;; Call it with the process of a commit, such as from an advice around `magit-run-git-with-editor', as here.
;;
;;   (define-advice magit-run-git-with-editor (:filter-return (process) hooks)
;;     (when (processp process)
;;       (magit-hook-output-watch process))
;;     process)

;;; Code:

(require 'ansi-color)
(require 'cl-lib)
(require 'color)
(require 'subr-x)

(declare-function posframe-show "posframe")
(declare-function posframe-hide "posframe")
(declare-function posframe-workable-p "posframe")

(defgroup magit-hook-output nil
  "Show the output of commit hooks in a buffer."
  :group 'magit-extensions)

(defcustom magit-hook-output-managers
  '((hk :regexp "\\_<hk run\\_>" :fold magit-hook-output-fold-hk)
    (lefthook :regexp "\\_<lefthook\\_>")
    (pre-commit :regexp "\\_<pre-commit\\_>")
    (husky :regexp "\\_<husky\\_>"))
  "Hook managers, found by a regexp on the repository's hook commands.
Each is (NAME :regexp REGEXP [:fold FUNCTION]).  FUNCTION takes the rows of output that a pipe gets, and returns them as
the manager shows them on a terminal.  The hook commands are those that git's configuration names (hook.<name>.command)
and the pre-commit script of the hooks directory."
  :type '(alist :key-type symbol :value-type plist))

(defcustom magit-hook-output-display 'posframe
  "Where the output shows while the hooks run.
`posframe' shows it as a band across the window that the commit started from, around `magit-hook-output-center', with
the posframe package.  Without it, as on a terminal, the band goes over the window's text.  `window' shows it in a
window, as `magit-hook-output-display-action' displays it.  Either way the output stays in the buffer
`magit-hook-output-buffer'."
  :type '(choice (const :tag "Band across the commit's window" posframe)
                 (const :tag "Window" window)))

(defcustom magit-hook-output-center 0.5
  "Where the middle of the band is, as a fraction of the window's height down from its top."
  :type 'number)

(defcustom magit-hook-output-display-action
  '((display-buffer-reuse-window display-buffer-at-bottom)
    (window-height . fit-window-to-buffer)
    (inhibit-same-window . t))
  "How the output buffer is displayed, as the ACTION of `display-buffer'."
  :type 'sexp)

(defcustom magit-hook-output-max-height 0.5
  "The most of the frame's height that the output window grows to."
  :type 'number)

(defface magit-hook-output-success '((t :inherit success))
  "Face of a step that passed.")

(defface magit-hook-output-failure '((t :inherit error))
  "Face of a step that failed.")

(defface magit-hook-output-warning '((t :inherit warning))
  "Face of a step that was aborted or skipped.")

(defface magit-hook-output-running '((t :inherit shadow))
  "Face of a step that runs.")

(defconst magit-hook-output-buffer "*magit-hook-output*")

(defconst magit-hook-output--band-buffer " *magit-hook-output-band*")

(defvar magit-hook-output--window nil
  "The window that the commit started from, which the band goes across.")

(defvar magit-hook-output--overlay nil
  "The overlay that shows the band in a window, where posframe cannot.")

(defvar magit-hook-output--width 0
  "The widest row of the band so far, which the indent follows, so that rows don't shift sideways.")

(defvar magit-hook-output--screen nil
  "The rows that the running commit's hooks drew, as a terminal shows them, from the top, with their SGR codes.")

(defvar magit-hook-output--row 0
  "The row of the cursor in `magit-hook-output--screen'.")

(defvar magit-hook-output--column 0
  "The column of the cursor in its row.")

(defvar magit-hook-output--pending ""
  "The start of a control sequence or CRLF that the next output completes.")

(defvar magit-hook-output--pen ""
  "The SGR codes in effect since the last reset, which the text written next takes.")

(defvar magit-hook-output--saved nil
  "The row and the column that ESC 7 saved, as a cons.")

(defvar magit-hook-output--process nil
  "The commit whose output shows.")

(defvar magit-hook-output--sync nil
  "Non-nil inside a synchronized update, which is shown only once it ends.")

(defvar magit-hook-output--manager nil
  "The hook manager of the running commit, an entry of `magit-hook-output-managers', or nil.")

(define-derived-mode magit-hook-output-mode special-mode "Hook-Output"
  "The output of a commit's hooks."
  (setq truncate-lines t))

(defun magit-hook-output--configured-commands (config)
  "The commands of CONFIG, the output of git config --get-regexp on hook.*, whose event is pre-commit, joined by lines."
  (let (commands events)
    (dolist (line (string-lines config t))
      (when (string-match "\\`hook\\.\\(.+\\)\\.\\(command\\|event\\) \\(.*\\)\\'" line)
        (if (equal (match-string 2 line) "command")
            (push (cons (match-string 1 line) (match-string 3 line)) commands)
          (push (cons (match-string 1 line) (match-string 3 line)) events))))
    (mapconcat #'cdr
               (seq-filter (lambda (command) (member (cons (car command) "pre-commit") events)) (nreverse commands))
               "\n")))

(defun magit-hook-output--hook-commands ()
  "The commands that run as the pre-commit hooks of the repository at `default-directory'."
  (with-temp-buffer
    (process-file "git" nil t nil "config" "--get-regexp" "^hook\\.")
    (let ((config (magit-hook-output--configured-commands (buffer-string))))
      (erase-buffer)
      (when (eq 0 (process-file "git" nil t nil "rev-parse" "--git-path" "hooks/pre-commit"))
        (let ((script (expand-file-name (string-trim (buffer-string)))))
          (erase-buffer)
          (when (file-readable-p script)
            (insert-file-contents script))))
      (concat config "\n" (buffer-string)))))

(defun magit-hook-output--detect ()
  "The entry of `magit-hook-output-managers' that runs the hooks at `default-directory', or nil."
  (when-let* ((commands (ignore-errors (magit-hook-output--hook-commands))))
    (seq-find (lambda (manager) (string-match-p (plist-get (cdr manager) :regexp) commands))
              magit-hook-output-managers)))

;;;###autoload
(defun magit-hook-output-watch (process)
  "Show the output of PROCESS, a commit, in a buffer until its message buffer opens."
  (process-put process 'magit-hook-output t)
  (setq magit-hook-output--screen nil magit-hook-output--row 0 magit-hook-output--column 0
        magit-hook-output--pending "" magit-hook-output--pen "" magit-hook-output--saved nil
        magit-hook-output--sync nil magit-hook-output--width 0
        magit-hook-output--manager (magit-hook-output--detect)
        magit-hook-output--process process
        magit-hook-output--window (selected-window))
  (let ((dir default-directory))
    (with-current-buffer (get-buffer-create magit-hook-output-buffer)
      (magit-hook-output-mode)
      (setq default-directory dir
            header-line-format (format " %s hooks" (or (car magit-hook-output--manager) "Commit")))
      (let ((inhibit-read-only t))
        (erase-buffer))))
  (add-function :before (process-filter process) #'magit-hook-output--output)
  (add-function :after (process-sentinel process) #'magit-hook-output--exit)
  ;; Through emacsclient, the message buffer opens without the sleeping editor's line
  (add-hook 'with-editor-mode-hook #'magit-hook-output--editor-opened))

(defun magit-hook-output--editor-opened ()
  "Stop showing the output, as the message buffer of the commit opens."
  (remove-hook 'with-editor-mode-hook #'magit-hook-output--editor-opened)
  (when (and (processp magit-hook-output--process) (process-get magit-hook-output--process 'magit-hook-output))
    (process-put magit-hook-output--process 'magit-hook-output nil)
    (magit-hook-output-hide)))

(defconst magit-hook-output--editor-line "WITH-EDITOR: "
  "The start of the line that the sleeping editor prints as the message buffer opens.")

(defun magit-hook-output--output (process string)
  (when (process-get process 'magit-hook-output)
    ;; The editor's line may come split, so the start of a line that may become it waits for the rest
    (let* ((s (concat (or (process-get process 'magit-hook-output-held) "") string))
           (editor (string-match (concat "^" magit-hook-output--editor-line) s))
           (last (or (string-search "\n" (reverse s)) (length s)))
           (held (and (not editor) (> last 0)
                      (string-prefix-p (substring s (- (length s) last)) magit-hook-output--editor-line)
                      (substring s (- (length s) last)))))
      (process-put process 'magit-hook-output-held held)
      (magit-hook-output--feed (substring s 0 (or editor (- (length s) (length held)))))
      (if editor
          (progn (magit-hook-output--draw)
                 (process-put process 'magit-hook-output nil)
                 (remove-hook 'with-editor-mode-hook #'magit-hook-output--editor-opened)
                 (magit-hook-output-hide))
        (unless magit-hook-output--sync
          (magit-hook-output--show))))))

(defconst magit-hook-output--sgr "\e\\[[0-9:;]*m"
  "An SGR code, which sets colors and takes no column.")

(defun magit-hook-output--index (row column)
  "The index in ROW of COLUMN, past the SGR codes before it, and ROW padded with spaces to reach it, as a cons."
  (let ((i 0) (c 0))
    (while (and (< i (length row))
                (or (< c column) (eq (string-match magit-hook-output--sgr row i) i)))
      (if (eq (string-match magit-hook-output--sgr row i) i)
          (setq i (match-end 0))
        (setq c (+ c (char-width (aref row i))) i (1+ i))))
    (if (< c column)
        (cons (concat row (make-string (- column c) ?\s)) (+ (length row) (- column c)))
      (cons row i))))

(defun magit-hook-output--current ()
  "The row of the cursor, made if the screen has fewer rows."
  (while (<= (length magit-hook-output--screen) magit-hook-output--row)
    (setq magit-hook-output--screen (append magit-hook-output--screen (list ""))))
  (nth magit-hook-output--row magit-hook-output--screen))

(defun magit-hook-output--set-current (row)
  (setf (nth magit-hook-output--row magit-hook-output--screen) row))

(defun magit-hook-output--state (row end)
  "The SGR codes of ROW before index END, which give the colors there."
  (let ((i 0) codes)
    (while (and (< i end) (string-match magit-hook-output--sgr row i) (< (match-beginning 0) end))
      (push (match-string 0 row) codes)
      (setq i (match-end 0)))
    (apply #'concat "\e[0m" (nreverse codes))))

(defun magit-hook-output--write (text)
  "Write TEXT, which has no control character, at the cursor in the colors of the pen, over what is there."
  (unless (string-empty-p text)
    (pcase-let* ((`(,row . ,from) (magit-hook-output--index (magit-hook-output--current) magit-hook-output--column))
                 (width (string-width text))
                 (`(,_ . ,to) (magit-hook-output--index row (+ magit-hook-output--column width)))
                 (to (min to (length row))))
      (magit-hook-output--set-current
       (concat (substring row 0 from) "\e[0m" magit-hook-output--pen text
               (magit-hook-output--state row to) (substring row to)))
      (setq magit-hook-output--column (+ magit-hook-output--column width)))))

(defun magit-hook-output--control (seq param final)
  "Act on the control sequence SEQ, of PARAM and FINAL, or on a line feed or a carriage return as SEQ."
  (let ((n (max 1 (string-to-number (or param "")))))
    (pcase (or final seq)
      ("\n" (setq magit-hook-output--row (1+ magit-hook-output--row) magit-hook-output--column 0)
            (magit-hook-output--current))
      ("\r" (setq magit-hook-output--column 0))
      ("\b" (setq magit-hook-output--column (max 0 (1- magit-hook-output--column))))
      ("\e7" (setq magit-hook-output--saved (cons magit-hook-output--row magit-hook-output--column)))
      ("\e8" (when magit-hook-output--saved
               (setq magit-hook-output--row (car magit-hook-output--saved)
                     magit-hook-output--column (cdr magit-hook-output--saved))))
      ("m" (setq magit-hook-output--pen
                 (if (member param '("" "0")) "" (concat magit-hook-output--pen seq))))
      ((or "H" "f") (let ((at (split-string param ";")))
                      (setq magit-hook-output--row (max 0 (1- (string-to-number (or (nth 0 at) ""))))
                            magit-hook-output--column (max 0 (1- (string-to-number (or (nth 1 at) "")))))))
      ("d" (setq magit-hook-output--row (1- n)))
      ("E" (setq magit-hook-output--row (+ magit-hook-output--row n) magit-hook-output--column 0))
      ("F" (setq magit-hook-output--row (max 0 (- magit-hook-output--row n)) magit-hook-output--column 0))
      ("A" (setq magit-hook-output--row (max 0 (- magit-hook-output--row n))))
      ("B" (setq magit-hook-output--row (+ magit-hook-output--row n)))
      ("C" (setq magit-hook-output--column (+ magit-hook-output--column n)))
      ("D" (setq magit-hook-output--column (max 0 (- magit-hook-output--column n))))
      ("G" (setq magit-hook-output--column (1- n)))
      ;; Erasing past the end of a row leaves it as it is
      ("K" (let* ((row (magit-hook-output--current))
                  (at (min (cdr (magit-hook-output--index row magit-hook-output--column)) (length row))))
             (magit-hook-output--set-current
              (pcase param
                ("2" "")
                ;; Up to the cursor, its own column too
                ("1" (let ((to (min (length row) (cdr (magit-hook-output--index row (1+ magit-hook-output--column))))))
                       (concat (make-string (1+ magit-hook-output--column) ?\s)
                               (magit-hook-output--state row to) (substring row to))))
                (_ (substring row 0 at))))))
      ("J" (pcase param
             ("2" (setq magit-hook-output--screen (make-list (length magit-hook-output--screen) "")))
             ;; Only the scrollback, which there is none of
             ("3")
             ("1" (magit-hook-output--current)
                  (dotimes (i magit-hook-output--row)
                    (setf (nth i magit-hook-output--screen) ""))
                  (magit-hook-output--control "\e[1K" "1" "K"))
             (_ (magit-hook-output--control "\e[K" nil "K")
                (setq magit-hook-output--screen (seq-take magit-hook-output--screen (1+ magit-hook-output--row))))))
      ((or "h" "l") (when (equal param "?2026")
                      (setq magit-hook-output--sync (equal final "h")))))))

(defun magit-hook-output--feed (string)
  "Draw STRING into the screen as a terminal would.
A hook may redraw its progress in place, as by moving the cursor up over its rows and erasing each, then printing them
anew, inside a synchronized update that shows only once it ends."
  (let* ((s (concat magit-hook-output--pending string))
         (end (or (string-match "\e\\(?:\\[[0-?]*[ -/]*\\|][^\a\e]*\\|[]][^\a\e]*\e\\|[ -/]+\\)?\\'" s)
                  (length s)))
         (start 0))
    (setq magit-hook-output--pending (substring s end)
          s (substring s 0 end))
    ;; Other escapes, such as character sets and OSC hyperlinks, take no column and are dropped
    (while (string-match (concat "\e\\[\\([0-?]*\\)[ -/]*\\([@-~]\\)\\|\e][^\a\e]*\\(?:\a\\|\e\\\\\\)"
                                 "\\|\e[ -/]*[0-~]\\|\n\\|\r\\|\b")
                         s start)
      (let ((text (substring s start (match-beginning 0)))
            (seq (match-string 0 s))
            (param (match-string 1 s))
            (final (match-string 2 s)))
        (setq start (match-end 0))
        (magit-hook-output--write text)
        (magit-hook-output--control seq param final)))
    (magit-hook-output--write (substring s start))))

(defun magit-hook-output--colors (row)
  "ROW with its SGR codes turned into faces, as a `face' property, which a buffer without font-lock shows too."
  (let ((row (let (ansi-color-context) (ansi-color-apply row)))
        (pos 0))
    (while (< pos (length row))
      (let ((next (next-single-property-change pos 'font-lock-face row (length row)))
            (face (get-text-property pos 'font-lock-face row)))
        (when face
          (put-text-property pos next 'face face row))
        (setq pos next)))
    row))

(defconst magit-hook-output--hk-row
  "\\`\\(?:\\(?1:[^[:ascii:]]\\) \\|  \\)\\(?2:[^[:space:]]+\\)\\(?: [-–] \\(?3:.*\\)\\)?\\'"
  "A row of hk's progress through a pipe, with a status or two spaces, the step, and a detail.")

(defun magit-hook-output--hk-face (status)
  (pcase status
    ("✔" 'magit-hook-output-success)
    ("✗" 'magit-hook-output-failure)
    ((or "⚠" "⏭") 'magit-hook-output-warning)
    (_ 'magit-hook-output-running)))

(defun magit-hook-output-fold-hk (rows)
  "Fold ROWS, hk's output through a pipe, into a row for each step, as hk shows them on a terminal.
Through a pipe, hk prints a row for each change of a step, with its status (❯ ✔ ✗ ⚠) or a detail.  The rows from the
first blank one on, such as the output of the steps that failed, stay as they are."
  (let ((steps nil)                     ; (NAME STATUS DETAIL), the last first
        (rest rows))
    (while (and rest (string-match magit-hook-output--hk-row (car rest)))
      (let* ((status (match-string 1 (car rest)))
             (name (match-string 2 (car rest)))
             (detail (match-string 3 (car rest)))
             (step (or (assoc name steps) (car (push (list name nil nil) steps)))))
        (when status
          (setf (nth 1 step) status))
        ;; A step that starts keeps the detail it had, and one that ends shows its own
        (when (or detail (and status (not (equal status "❯"))))
          (setf (nth 2 step) detail)))
      (setq rest (cdr rest)))
    (append (mapcar (pcase-lambda (`(,name ,status ,detail))
                      (concat (propertize (or status " ") 'face (magit-hook-output--hk-face status))
                              " " name
                              (and detail (propertize (concat " – " detail) 'face 'shadow))))
                    (reverse steps))
            rest)))

(defun magit-hook-output--render ()
  "The rows to show, which are the output as a terminal shows it, folded for the hook manager."
  (let ((rows (mapcar #'magit-hook-output--colors
                      ;; A final line feed leaves an empty row, which a terminal shows as nothing
                      (let ((screen (reverse magit-hook-output--screen)))
                        (while (and screen (string-empty-p (car screen)))
                          (pop screen))
                        (reverse screen))))
        (fold (plist-get (cdr magit-hook-output--manager) :fold)))
    (if fold (funcall fold rows) rows)))

(defun magit-hook-output--band-p ()
  "Whether the output shows as a band."
  (eq magit-hook-output-display 'posframe))

(defun magit-hook-output--posframe-p ()
  "Whether posframe can show the band."
  (and (require 'posframe nil t)
       (posframe-workable-p)))

(defun magit-hook-output--background ()
  "A light tint of the theme's `highlight' over the default background."
  (let ((bg (color-name-to-rgb (face-background 'default nil t)))
        (tint (color-name-to-rgb (face-background 'highlight nil t))))
    (if (and bg tint)
        (apply #'color-rgb-to-hex
               (append (cl-mapcar (lambda (b c) (+ (* 0.93 b) (* 0.07 c))) bg tint) '(2)))
      (face-background 'header-line nil t))))

(defun magit-hook-output--poshandler (info)
  "The position of the band of INFO, as posframe gives it, across its window.
Its middle is at `magit-hook-output-center' of the window."
  (let ((top (plist-get info :parent-window-top))
        (height (plist-get info :parent-window-height))
        (band (plist-get info :posframe-height)))
    (cons (plist-get info :parent-window-left)
          (+ top (max 0 (min (- (floor (* magit-hook-output-center height)) (/ band 2))
                             (- height band)))))))

(defun magit-hook-output--target ()
  "The window that the band goes across."
  (if (window-live-p magit-hook-output--window) magit-hook-output--window (selected-window)))

(defun magit-hook-output--title (width)
  "A rule WIDTH columns wide with the name of the hooks at its center."
  (let* ((title (format " %s hooks " (or (car magit-hook-output--manager) "commit")))
         (left (/ (- width (string-width title)) 2))
         (right (- width left (string-width title) 1)))
    (concat (propertize (make-string (max 0 left) ?\u2500) 'face 'shadow)
            title
            (propertize (make-string (max 0 right) ?\u2500) 'face 'shadow))))

(defun magit-hook-output--band (rows width)
  "The text of the band of ROWS, WIDTH columns wide, under a titled rule and above a blank line, or nil without rows.
The rows are indented together, so that the widest so far is centered."
  (when-let* ((rows (last (seq-remove #'string-blank-p rows)
                          (max 1 (/ (window-body-height (magit-hook-output--target)) 2)))))
    (setq magit-hook-output--width (apply #'max magit-hook-output--width (mapcar #'string-width rows)))
    (let ((indent (make-string (max 1 (/ (- width magit-hook-output--width) 2)) ?\s)))
      (concat (magit-hook-output--title width) "\n"
              (mapconcat (lambda (row) (concat indent row)) rows "\n") "\n "))))

(defun magit-hook-output--show-band (rows)
  "Show ROWS as a band across the middle of the commit's window, with posframe or else over its text."
  (if (magit-hook-output--posframe-p)
      (with-selected-window (magit-hook-output--target)
        (when-let* ((width (window-total-width))
                    (band (magit-hook-output--band rows width)))
          (posframe-show magit-hook-output--band-buffer
                         :string band
                         :poshandler #'magit-hook-output--poshandler
                         :width width :min-width width
                         :max-height (+ 2 (/ (window-body-height) 2))
                         :background-color (magit-hook-output--background)
                         :foreground-color (face-foreground 'default nil t)
                         :lines-truncate t)))
    (magit-hook-output--show-overlay rows)))

(defun magit-hook-output--show-overlay (rows)
  "Show ROWS as a band over the text of the commit's window, around `magit-hook-output-center'."
  (when-let* ((window (magit-hook-output--target))
              (band (magit-hook-output--band rows (window-body-width window))))
    (with-selected-window window
      (let* ((height (1+ (cl-count ?\n band)))
             (target (max 0 (min (- (window-body-height) height)
                                 (- (floor (* magit-hook-output-center (window-body-height))) (/ height 2)))))
             (pos nil)
             (short 0))
        (save-excursion
          (goto-char (window-start))
          (setq short (forward-line target))
          ;; A buffer shorter than the window ends above the band, which blank lines then reach
          (unless (bolp) (setq short (1+ short)))
          (setq pos (point)))
        (let ((text (concat band "\n")))
          (add-face-text-property 0 (length text) `(:background ,(magit-hook-output--background) :extend t) t text)
          (unless magit-hook-output--overlay
            (setq magit-hook-output--overlay (make-overlay pos pos)))
          (move-overlay magit-hook-output--overlay pos pos (window-buffer window))
          (overlay-put magit-hook-output--overlay 'window window)
          (overlay-put magit-hook-output--overlay 'before-string
                       (concat (make-string short ?\n) text)))))))

(defun magit-hook-output--draw ()
  "Draw the rows into the output buffer, and return them."
  (when-let* ((buffer (get-buffer magit-hook-output-buffer)))
    (let ((rows (magit-hook-output--render)))
      (with-current-buffer buffer
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert (mapconcat #'identity rows "\n"))))
      rows)))

(defun magit-hook-output--show ()
  "Draw the rows into the output buffer, and show them as a band or in a window."
  (when-let* ((buffer (get-buffer magit-hook-output-buffer)))
    (let ((rows (magit-hook-output--draw)))
      (if (magit-hook-output--band-p)
          (magit-hook-output--show-band rows)
        (when-let* ((window (display-buffer buffer magit-hook-output-display-action)))
          (fit-window-to-buffer window (floor (* magit-hook-output-max-height (frame-height))))
          (set-window-point window (with-current-buffer buffer (point-max))))))))

(defun magit-hook-output--exit (process _event)
  (when (and (memq (process-status process) '(exit signal))
             (process-get process 'magit-hook-output))
    (process-put process 'magit-hook-output nil)
    (remove-hook 'with-editor-mode-hook #'magit-hook-output--editor-opened)
    (magit-hook-output--feed (or (process-get process 'magit-hook-output-held) ""))
    (magit-hook-output--show)
    (cond ((zerop (process-exit-status process))
           (magit-hook-output-hide))
          ;; The band of a failed commit stays until the next key, and its output in the buffer
          ((magit-hook-output--band-p)
           (add-hook 'pre-command-hook #'magit-hook-output-hide)))))

(defun magit-hook-output-hide ()
  "Hide the band and close the windows of the output buffer, which keeps the output."
  (interactive)
  (remove-hook 'pre-command-hook #'magit-hook-output-hide)
  (when (and (featurep 'posframe) (get-buffer magit-hook-output--band-buffer))
    (posframe-hide magit-hook-output--band-buffer))
  (when magit-hook-output--overlay
    (delete-overlay magit-hook-output--overlay)
    (setq magit-hook-output--overlay nil))
  (when-let* ((buffer (get-buffer magit-hook-output-buffer)))
    (dolist (window (get-buffer-window-list buffer nil t))
      (quit-window nil window))))

(provide 'magit-hook-output)

;;; magit-hook-output.el ends here
