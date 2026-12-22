;;; dc-dired.el --- fixups for dired mode  -*- coding: utf-8; lexical-binding: t; -*-
;;
;; Author: Dino Chiesa
;; Created: Sat, 31 Mar 2012  10:31
;; Package-Requires: ()
;; Version: 2025.05.26
;; URL: https://github.com/DinoChiesa/dpchiesa-elisp/blob/master/dc-dired.el
;; License: Public Domain
;; Keywords: dired

;;; Commentary:

;; Extensions and fixups for `dired-mode':
;; - Sort cycling across mtime, ctime, size, extension, and name (`dc-dired/sort-cycle').
;; - Large file-size formatting (`ls-lisp-format-file-size').
;; - Two-window Dired copy and move (`dc-dired/copy-file-to-dir-in-other-window',
;;   `dc-dired/move-file-to-dir-in-other-window').
;; - Auto-revert on switching to local Dired buffers.
;; - File helpers: `dc-dired/do-find', `dc-dired/copy-filename',
;;   `dc-dired/kill-new-file-contents', and Windows Junction/SymbolicLink
;;   support in `dc-dired/do-symlink'.
;; - Out-of-band SCP between local and remote TRAMP/Cloudtop Dired buffers
;;   (`dc-dired/scp-other-side').

;; To use it, place something like this in your .emacs file:
;;
;; (use-package dired
;;   :ensure nil
;;   :config
;;   (require 'dc-dired)
;;   ;; eliminate the gid in dired when using ls-lisp (eg, on windows)
;;   (setq ls-lisp-verbosity '(links uid)))

;;; Code:

(require 'autorevert)
(require 'cl-lib)
(require 'dired)
(require 'dired-aux)
(require 'ls-lisp)
(require 'pulse)
(require 'seq)
(require 'subr-x)

;;; Sorting


(defvar dc-dired-time-format-switch "--time-style=long-iso"
  "Switch to use for time format. Always prefixed after rotating the sort switches.")

(defun dc-dired--available-switches ()
  "Return the list of one-character `ls' sort switches supported on this OS."
  ;; On MacOS, the builtin ls program does not do the -X option. (lame)
  ;; The MacPorts or brew versions of GNU ls does. If it exists, use it.
  ;; the -X is used by dired-fixups for sorting by extension.
  (cond
   ((eq system-type 'darwin)
    (if (and ls-lisp-use-insert-directory-program
             (stringp insert-directory-program)
             (string-suffix-p "gls" insert-directory-program)
             (file-executable-p insert-directory-program))
        '("t" "U" "S" "X" "")
      '("t" "U" "S" "")))
   ((eq system-type 'gnu/linux)
    '("t" "U" "S" "X" ""))
   (t
    '("t" "U" "S" ""))))

(defvar dc-dired-sort-switches-to-cycle (dc-dired--available-switches) ;; eg '("t" "U" "S" "")
  "The one-character switches to cycle through for dired with `dired-sort-toggle'.
The toggle scheme: cycle through these switches:  -t  -U -S, and (maybe) -X,
to sort by:
  -t = last mod time
  -U = time of file creation
  -S = size
  -X = extension (not always available)
  default = name")

(defun ls-lisp-format-file-size (f-size human-readable)
  "Format F-SIZE for `ls-lisp', optionally HUMAN-READABLE.
Redefines the function from `ls-lisp.el' to support very large files
(>10GB, where the default 8-digit column overflows)."
  (if (or (not human-readable) (< f-size 1024))
      (format (if (floatp f-size) " %11.0f" " %11d") f-size)
    (cl-do ((f-size (/ f-size 1024.0) (/ f-size 1024.0))
            ;; kilo, mega, giga, tera, peta, exa
            (post-fixes (list "k" "M" "G" "T" "P" "E") (cdr post-fixes)))
        ((or (< f-size 1024) (null (cdr post-fixes)))
         (format " %10.0f%s" f-size (car post-fixes))))))


(defun dc-dired--next-sorting-switch (old)
  "Return the next sorting switch, a one-character string, after OLD."
  (let ((found (member old dc-dired-sort-switches-to-cycle)))
    (or (and found
             (or (cadr found) "t"))
        "t")))

(defun dc-dired/sort-cycle (&optional arg)
  "Cycle Dired sort order across mtime, ctime, size, extension, and name.
Replacement for `dired-sort-toggle' bound to `s'.

With optional ARG, set that switch directly instead of cycling.
ARG should be one of `dc-dired-sort-switches-to-cycle' (e.g. \"t\",
\"U\", \"S\", \"X\", or \"\"); an unrecognized ARG sorts by name."
  (interactive)
  (setq dired-actual-switches
        (let (case-fold-search)
          (cond
           ;; set new switch to passed-in value
           ((and arg (member arg dc-dired-sort-switches-to-cycle))
            (dc-dired--generate-new-sorting-switch-string arg))

           ;; invalid arg; just sort by name
           (arg
            (dc-dired--generate-new-sorting-switch-string ""))

           ;; Rotate among the available sort switches.
           (t
            ;; Strip off the time-format switch. The logic in this module
            ;; currently forces it to always be suffixed to any dired switches.
            (let ((switches-without-time-format
                   (string-trim
                    (if (not (string-blank-p (or dc-dired-time-format-switch "")))
                        (string-remove-prefix
                         dc-dired-time-format-switch
                         (string-remove-suffix dc-dired-time-format-switch
                                               dired-actual-switches))
                      dired-actual-switches))))

              ;; The following will rotate the sorting switches, and then re-apply the time
              ;; format switch if it is available.
              ;; There are two cases. (a) The existing switches have a space, (b) the existing
              ;; switches do not use a space.
              (cond
               ;; This case handles the situation in which the options to ls are not concatted.
               ((string-match " " switches-without-time-format)
                (let ((n 0)
                      (L (1- (length dc-dired-sort-switches-to-cycle)))
                      result)
                  (while (and (< n L) (not result))
                    (let ((cur-switch (nth n dc-dired-sort-switches-to-cycle)))
                      (if (and (not (string= cur-switch ""))
                               (string-match (concat " -" cur-switch "\\'") switches-without-time-format))
                          (let ((next-switch (dc-dired--next-sorting-switch cur-switch))
                                (prefix (substring switches-without-time-format 0 (match-beginning 0))))
                            (setq result
                                  (if (string= next-switch "")
                                      prefix
                                    (concat prefix " -" next-switch))))))
                    (setq n (1+ n)))
                  (or result
                      (concat switches-without-time-format " -t"))))

               ;; the options to ls are collapsed, no intervening spaces
               (t
                (let* ((switches-regex
                        (concat "[" (mapconcat #'identity dc-dired-sort-switches-to-cycle "") "]"))
                       (old-sorting-switch
                        (if (string-match switches-regex switches-without-time-format)
                            (substring switches-without-time-format (match-beginning 0) (match-end 0))
                          "")))
                  (dc-dired--generate-new-sorting-switch-string
                   (dc-dired--next-sorting-switch old-sorting-switch)
                   switches-without-time-format)))))))))

  (dc-dired--sort-set-modeline dired-actual-switches)
  (if (not (string-blank-p (or dc-dired-time-format-switch "")))
      (setq dired-actual-switches
            ;; 20260228-1401 - On windows anyway (maybe because of ls-lisp?) if
            ;; the time-format switch appears before the other "-la?" switches,
            ;; then the 'a' is apparently ignored, which means the dot and
            ;; double-dot (current and parent dir) are not shown in dired. So
            ;; this logic appends the time-format switch.
            (concat dired-actual-switches " " dc-dired-time-format-switch)))

  (revert-buffer))


(defun dc-dired--generate-new-sorting-switch-string (new &optional old)
  "Build a collapsed `-la' switch string using NEW sort switch.
Preserves any extra non-sorting flags from OLD."
  (concat
   "-la"
   ;; strip -la and any other sorting switches
   (replace-regexp-in-string
    (concat "[-la" (mapconcat #'identity dc-dired-sort-switches-to-cycle "") "]")
    ""
    (or old ""))
   new))


(defun dc-dired--sort-set-modeline (switches)
  "Update `mode-name' in Dired to reflect the active sort in SWITCHES.
Cribbed from `dired-sort-set-modeline' in `dired.el' to support the
sort modes defined in `dc-dired/sort-cycle'."
  ;; Set modeline display according to dired-actual-switches.
  ;; Modeline display of "by name" or "by date" guarantees the user a
  ;; match with the corresponding regexps.  Non-matching switches are
  ;; shown literally.
  (when (eq major-mode 'dired-mode)
    (setq mode-name
          (let (case-fold-search)
            (cond ((string-match "-[^t]*t[^t]*$" switches)
                   "Dired/mtime")
                  ((string-match "\\b-[^U]*U[^U]*$" switches)
                   "Dired/ctime")
                  ((string-match "\\b-[^X]*X[^X]*$" switches)
                   "Dired/ext")
                  ((string-match "\\b-[^S]*S[^S]*$" switches)
                   "Dired/sz")
                  ((string-match "\\b-[^SXUt]*$" switches)
                   "Dired/name")
                  (t
                   (concat "Dired " dired-actual-switches)))))
    (force-mode-line-update)))

;;; Two-Window Copy & Move

;; nifty utility function
(defun dc-dired/do-find (&optional arg)
  "Visit marked files, the file at point, or the next ARG files."
  (interactive "P")
  (let* ((fn-list
          (dired-get-marked-files nil arg)))
    (mapc #'find-file fn-list)))

(defun dc-dired--mode-for-buffer (&optional buffer-or-string)
  "Return the major mode associated with BUFFER-OR-STRING (or current buffer)."
  (with-current-buffer (or buffer-or-string (current-buffer))
    major-mode))

(defun dc-dired--other-visible-dired-buffers ()
  "Return a deduplicated list of other visible `dired-mode' buffers in this frame."
  (seq-uniq
   (delq nil (mapcar (lambda (w)
                       (let ((b (window-buffer w)))
                         (and (not (eq b (current-buffer)))
                              (eq (dc-dired--mode-for-buffer b) 'dired-mode)
                              b)))
                     (window-list)))))

(defun dc-dired--other-window-dired-dir (&optional predicate)
  "Return the other visible Dired window's directory, if unique.
When PREDICATE is non-nil, only return it if PREDICATE returns non-nil."
  (let ((others (dc-dired--other-visible-dired-buffers)))
    (when (= (length others) 1)
      (let ((dir (with-current-buffer (car others) default-directory)))
        (when (or (null predicate) (funcall predicate dir))
          dir)))))

(defun dc-dired--copy-or-move-other-window (operation &optional arg)
  "Copy or move the marked files (or next ARG files) to another Dired window.
OPERATION is a symbol, either `COPY' or `MOVE'.
This works with files or directories."
  (unless (eq major-mode 'dired-mode)
    (error "Works only when current-buffer is in dired-mode"))
  (let ((other-visible-dired-buffers (dc-dired--other-visible-dired-buffers)))

    (unless (= (length other-visible-dired-buffers) 1)
      (error "Can %s only if exactly 2 dired windows are visible"
             (downcase (symbol-name operation))))

    (let ((fns (cond
                ((eq operation 'COPY)
                 '(copy-file copy-directory))
                ((eq operation 'MOVE)
                 '(rename-file rename-file))
                (t
                 (error "Unsupported operation: %s" operation))))
          (dst-dir (file-name-as-directory
                    (expand-file-name
                     (with-current-buffer (car other-visible-dired-buffers)
                       default-directory)))))
      (when (file-equal-p default-directory dst-dir)
        (user-error "Source and destination Dired directories are the same"))
      (mapc (lambda (f)
              (let ((fn (if (file-directory-p f) (cadr fns) (car fns))))
                (funcall fn f dst-dir 1)))
            (dired-get-marked-files nil arg))
      (with-current-buffer (car other-visible-dired-buffers)
        (revert-buffer))
      (revert-buffer))))


(defun dc-dired/move-file-to-dir-in-other-window (&optional arg)
  "Move marked files (or next ARG files) to the other visible Dired window."
  (interactive "P")
  (dc-dired--copy-or-move-other-window 'MOVE arg))

(defun dc-dired/copy-file-to-dir-in-other-window (&optional arg)
  "Copy marked files (or next ARG files) to the other visible Dired window."
  (interactive "P")
  (dc-dired--copy-or-move-other-window 'COPY arg))

;;; Auto-Revert & Shell

;; 20260704-1538: Use built-in auto-revert-mode on visible buffers,
;; and refresh immediately when switching back to a Dired buffer.
(setq auto-revert-buffer-list-filter #'get-buffer-window)

(defun dc-dired--autorevert-on-switch ()
  "Immediately run `auto-revert-handler' when switching to a local Dired buffer."
  (when (and (eq major-mode 'dired-mode)
             (bound-and-true-p auto-revert-mode)
             (not (file-remote-p default-directory)))
    (auto-revert-handler)))

(add-hook 'buffer-list-update-hook #'dc-dired--autorevert-on-switch)

;; When opening a file from dired, it will use the command guessed here.  A
;; function by this name was originally by dired-x, which I do not use, hence
;; this definition.
(defun dired-guess-shell-command (_prompt files)
  "Guess and read a shell command for FILES in Dired.
Invoked by `dired-read-shell-command'."
  (if (= (length files) 1)

      (let* ((file (car files))
             (prompt (concat "! on " file " "))
             (ext (file-name-extension file))
             (initial
              (if (member ext '("png" "jpg" "gif"))
                  ;;(concat "open -a seashore " (car files))
                  ;; TODO: fix. This works for macos but not other platforms.
                  (concat "open -a preview " (car files))
                "")))
        (read-shell-command prompt initial))

    (let ((prompt (concat "! on ["
                          (mapconcat #'identity files " ")
                          "] ")))

      (read-shell-command prompt))))

;;; File Operations

(defun dc-dired/do-symlink (&optional arg)
  "Create a symlink or junction for marked files or file at point.
On Windows, creates a Junction if target is a directory, or a
SymbolicLink if target is a file using `pwsh' or `powershell'.  On other
OSes, calls `dired-do-symlink' with ARG."
  (interactive "P")
  (if (eq system-type 'windows-nt)
      (let* ((pwsh (or (executable-find "pwsh")
                       (executable-find "powershell")
                       "powershell"))
             (files (dired-get-marked-files nil arg))
             (other-dired-dir (dc-dired--other-window-dired-dir))
             (target-dir (or other-dired-dir default-directory)))
        (dolist (file files)
          (let* ((file-is-dir (file-directory-p file))
                 (default-link-path (expand-file-name (file-name-nondirectory file) target-dir))
                 (prompt (format "Name for new %s pointing to %s: "
                                 (if file-is-dir "Junction" "SymbolicLink")
                                 (file-name-nondirectory file)))
                 (link-path (read-file-name prompt target-dir default-link-path))
                 (existing-file (replace-regexp-in-string "'" "''" (expand-file-name file) t t))
                 (abs-link (replace-regexp-in-string "'" "''" (expand-file-name link-path) t t))
                 (cmd (format
                       (if file-is-dir
                           "New-Item -ItemType Junction -Path '%s' -Value '%s'"
                         "New-Item -ItemType SymbolicLink -Path '%s' -Target '%s'")
                       abs-link existing-file)))
            (message "Running PowerShell: %s" cmd)
            (with-temp-buffer
              (let ((exit-code (call-process pwsh nil t nil "-NoProfile" "-Command" cmd)))
                (unless (zerop exit-code)
                  (error "Symlink failed (exit %d): %s" exit-code (string-trim (buffer-string))))))))
        (revert-buffer)
        (when other-dired-dir
          (mapc (lambda (w)
                  (with-selected-window w
                    (when (eq major-mode 'dired-mode)
                      (revert-buffer))))
                (window-list))))
    (dired-do-symlink arg)))

(defun dc-dired--pulse-copy (text &optional beg end)
  "Copy TEXT to the kill ring with brief pulse and echo-area feedback.
Pulses the region from BEG to END when provided, otherwise the current line."
  (kill-new text)
  (if (and beg end)
      (pulse-momentary-highlight-region beg end)
    (pulse-momentary-highlight-one-line (point)))
  (message "Copied: %s" text))

(defun dc-dired/copy-filename (&optional arg)
  "Copy filename or portion of filename into the kill ring.
If the buffer is writable (e.g. WDired), acts as standard `kill-line'.
If point is past the first character of the filename on the current line,
copies only the remainder of the filename from point.
Otherwise, copies the full basename (or marked files).
With prefix (C-u), copies the fully-qualified path."
  (interactive "P")
  (if (or (not buffer-read-only)
          (not (derived-mode-p 'dired-mode)))
      (call-interactively #'kill-line)
    (let* ((pt (point))
           (file-beg (save-excursion (dired-move-to-filename)))
           (file-end (save-excursion (when file-beg (dired-move-to-end-of-filename t)))))
      (cond
       ;; With prefix: copy full path (or marked files)
       (arg
        (let* ((paths (dired-get-marked-files nil))
               (str (mapconcat #'identity paths " ")))
          (dc-dired--pulse-copy str file-beg file-end)))

       ;; Point is past the first character of the filename: copy remainder
       ((and file-beg file-end (> pt file-beg) (<= pt file-end))
        (let ((remainder (buffer-substring-no-properties pt file-end)))
          (dc-dired--pulse-copy remainder pt file-end)))

       ;; Point is at or before the first character: copy full basename(s)
       (file-beg
        (let* ((paths (dired-get-marked-files nil))
               (basenames (mapcar #'file-name-nondirectory paths))
               (str (mapconcat #'identity basenames " ")))
          (dc-dired--pulse-copy str file-beg file-end)))

       ;; Fallback on non-file lines (e.g. directory header line)
       (t
        (let ((dir (dired-current-directory)))
          (if dir
              (let ((name (file-name-nondirectory (directory-file-name dir))))
                (dc-dired--pulse-copy name))
            (message "No file on this line"))))))))

(defun dc-dired/kill-new-file-contents (&optional arg)
  "Copy the contents of marked files (or next ARG files) into the kill ring."
  (interactive "P")
  (let ((filename-list (dired-get-marked-files nil arg)))
    (mapc (lambda (f)
            (with-temp-buffer
              (insert-file-contents f)
              (kill-new
               (buffer-substring-no-properties (point-min) (point-max)))))
          filename-list)))


;; This fn redefined here to change the doc string, only.
;; The current doc string is not helpful.
(defun dired-do-touch (&optional arg)
  "Change the timestamp of the marked (or next ARG) files.
This calls touch. With prefix, accepts timestamp in
[[CC]YY]MMDDhhmm[.SS] format.  When invoked interactively, you can pull
the current file timestamp of the file at point into the minibuffer, by
typing M-n ."
  (interactive "P")
  (dired-do-chxxx "Timestamp" dired-touch-program 'touch arg))

;; eliminate the error message:
;; "ls does not support --dired; see `dired-use-ls-dired' for more details."
(setq dired-use-ls-dired nil)


(setq dired-listing-switches (concat "-la " dc-dired-time-format-switch))
;; (setq dired-actual-switches "--time-style=long-iso -laS")


;;; Remote SCP

(defcustom dc-dired-remote-base nil
  "Default remote TRAMP base path for `dc-dired/scp-other-side'.
When non-nil (for example \"/scp:host:/home/user/\"), used as the fallback
destination when copying from a local Dired buffer with no remote Dired
buffer visible in another window."
  :type '(choice (const :tag "None" nil) string)
  :group 'dired)

(defvar dc-dired-remote-history nil
  "History list of recent remote destination paths (max 5).")

(defvar dc-dired-local-base "~/Downloads/"
  "Default local destination when copying from a remote dired buffer.")

(defvar dc-dired-local-history nil
  "History list of recent local destination paths (max 5).")

(defun dc-dired--to-scp-arg (path)
  "Convert PATH (either a local path or a TRAMP path) into an argument for `scp'."
  (if (file-remote-p path)
      (let ((user (file-remote-p path 'user))
            (host (file-remote-p path 'host))
            (localname (file-remote-p path 'localname)))
        (format "%s%s:%s"
                (if user (concat user "@") "")
                host
                localname))
    (expand-file-name path)))

(defun dc-dired--run-scp (src dest-dir)
  "Run `scp -r -p' synchronously to copy SRC into DEST-DIR.
Signals an error on non-zero exit."
  (let ((src-arg (dc-dired--to-scp-arg src))
        (dest-arg (dc-dired--to-scp-arg dest-dir))
        ;; `call-process' runs locally and fails if `default-directory' is a
        ;; remote TRAMP path or does not exist on the local machine.
        (default-directory (expand-file-name "~/")))
    (with-temp-buffer
      (let ((exit-code (call-process "scp" nil t nil "-r" "-p" src-arg dest-arg)))
        (unless (zerop exit-code)
          (error "scp failed (exit %d): %s" exit-code (string-trim (buffer-string))))))))

(defun dc-dired--copy-files-to (files prompt base history-var format-path)
  "Copy FILES to a directory read in the minibuffer with PROMPT.
If another visible window is a `dired-mode' buffer on the target side
\(local when copying from remote, or remote when copying from local\), its
directory is suggested as the default destination; otherwise the most recent
entry in HISTORY-VAR, else BASE.
The destination paths, transformed by FORMAT-PATH, go on the kill ring."
  (let* ((history (symbol-value history-var))
         (src-is-remote (file-remote-p default-directory))
         (other-dired-dir
          (dc-dired--other-window-dired-dir
           (lambda (dir)
             (if src-is-remote
                 (not (file-remote-p dir))
               (file-remote-p dir)))))
         (default-dest (or other-dired-dir (car history) base)))
    (unless default-dest
      (user-error "No remote destination configured (set `dc-dired-remote-base')"))
    (let* ((target-dir
            (progn
              (when (and (file-remote-p default-dest)
                         (not (file-remote-p default-dest nil t)))
                (message "Connecting to %s..." (file-remote-p default-dest 'host))
                (ignore (file-directory-p default-dest)))
              (let ((file-name-history history)
                    (default-directory default-dest))
                (read-directory-name
                 (format prompt (length files))
                 default-dest
                 default-dest
                 t))))
           (expanded-target
            (file-name-as-directory (expand-file-name target-dir (or base default-dest))))
           copied-paths)

      ;; Cache destination: deduplicate and keep only the 5 most recent
      (set history-var
           (seq-take (cons expanded-target (delete expanded-target history)) 5))

      (dolist (file files)
        (let* ((filename (file-name-nondirectory file))
               (dest (expand-file-name filename expanded-target))
               (is-dir (file-directory-p file))
               (confirm-prompt (if is-dir
                                   (format "%s exists; merge into it? " dest)
                                 (format "File %s already exists; overwrite? " dest))))
          (when (or (not (file-exists-p dest))
                    (y-or-n-p confirm-prompt))
            (message "Copying %s to %s..." filename expanded-target)
            (dc-dired--run-scp file expanded-target)
            (message "Copying %s to %s...done" filename expanded-target)
            (push (funcall format-path dest) copied-paths))))

      ;; Copy to kill-ring and system clipboard
      (when copied-paths
        (kill-new (string-join (nreverse copied-paths) "\n"))
        (when other-dired-dir
          (dolist (buf (dc-dired--other-visible-dired-buffers))
            (with-current-buffer buf
              (when (equal (file-name-as-directory (expand-file-name default-directory))
                           expanded-target)
                (revert-buffer)))))))))

(defun dc-dired/scp-other-side ()
  "Copy the current file (or marked files) to the other side.
From a local dired buffer, copy to a remote directory (another visible
remote dired window, recent history, or `dc-dired-remote-base').
From a remote (TRAMP) dired buffer, copy to a local directory."
  (interactive)
  (let ((files (dired-get-marked-files nil current-prefix-arg)))
    (if (file-remote-p default-directory)
        (dc-dired--copy-files-to
         files "Copy %d file(s) to local: "
         dc-dired-local-base 'dc-dired-local-history
         #'abbreviate-file-name)
      (dc-dired--copy-files-to
       files "SCP %d file(s) to remote: "
       dc-dired-remote-base 'dc-dired-remote-history
       ;; Strip `dc-dired-remote-base' and prepend "~/", or fall back to remote localname
       (lambda (dest)
         (if (and dc-dired-remote-base
                  (string-prefix-p dc-dired-remote-base dest))
             (concat "~/" (file-relative-name dest dc-dired-remote-base))
           (or (file-remote-p dest 'localname) dest)))))))

(provide 'dc-dired)

;;; dc-dired.el ends here

