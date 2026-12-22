;;; dc-utils.el --- System, Package Management, and Calendar utilities   -*- coding: utf-8; lexical-binding: t; -*-

;; Author: Dino Chiesa
;; Created: Wed, 17 Jul 2013
;; Package-Requires: ((emacs "29.1"))
;; Keywords: sys utility

;;; Commentary:

;; System management, package cleanup, window title, and calendar display.

;;; Code:

(require 'subr-x)
(require 'ansi-color)
(require 'package nil t)

(defvar view-mode-map)
(declare-function package--removable-packages "package" ())

;;; Frame & Buffer Helpers

(defun dc-utils/toggle-frame-split ()
  "If the frame is split vertically, split it horizontally or vice versa.
This works only when the frame is split into exactly two windows."
  (interactive)
  (unless (= (length (window-list)) 2)
    (error "Can toggle only if the frame is split in two"))
  (let ((split-vertically-p (window-combined-p))
        (this-buf (window-buffer))
        (this-start (window-start))
        (this-point (window-point)))
    (delete-window)
    (let ((new-win (if split-vertically-p
                       (split-window-horizontally)
                     (split-window-vertically))))
      (set-window-buffer new-win this-buf)
      (set-window-start new-win this-start)
      (set-window-point new-win this-point)
      (select-window new-win))))

(defun dc-utils/resize-big ()
  "Quick resize to 128x68."
  (interactive)
  (set-frame-height (selected-frame) 68)
  (set-frame-width (selected-frame) 128))

(defun dc-utils/rename-file-and-buffer (new-name)
  "Rename both current buffer and file it visits to NEW-NAME."
  (interactive "sNew name: ")
  (let* ((name (buffer-name))
         (filename (buffer-file-name))
         (new-path (and filename
                        (expand-file-name new-name (file-name-directory filename))))
         (new-buf-name (and new-path (file-name-nondirectory new-path))))
    (cond
     ((not filename)
      (message "Buffer '%s' is not visiting a file!" name))
     ((and (get-buffer new-buf-name)
           (not (eq (get-buffer new-buf-name) (current-buffer))))
      (message "A buffer named '%s' already exists!" new-buf-name))
     (t
      (rename-file filename new-path 1)
      (set-visited-file-name new-path t t)))))

(defun dc-utils--find-file-with-line-number (original-fn &rest args)
  "Advice for `find-file'. Parses filenames like file.js:14:10."
  (save-match-data
    (let* ((path (nth 0 args))
           (match (and (stringp path)
                       (not (file-exists-p path))
                       (string-match "^\\(.*?\\):\\([0-9]+\\):?\\([0-9]*\\)$" path)))
           (line-no (and match
                         (match-string 2 path)
                         (string-to-number (match-string 2 path))))
           (col-no (and match
                        (match-string 3 path)
                        (string-to-number (match-string 3 path))))
           (new-path (and match (match-string 1 path))))
      (when line-no
        (pop args)
        (push new-path args))
      (let ((result (apply original-fn args)))
        (when (and line-no (bufferp result))
          (with-current-buffer result
            (goto-char (point-min))
            (forward-line (1- line-no))
            (when (> col-no 0)
              (goto-char (min (+ (line-beginning-position) (1- col-no))
                              (line-end-position))))))
        result))))

(defun dc-utils/setup-find-file-advice ()
  "Enable line-number parsing advice on `find-file'."
  (advice-add 'find-file :around #'dc-utils--find-file-with-line-number))

;;; Project Scaffolding

(defun dc-utils/jshintrc-find ()
  "Return the directory containing the nearest .jshintrc file, or nil."
  (interactive)
  (let ((dir (locate-dominating-file default-directory ".jshintrc")))
    (when (called-interactively-p 'interactive)
      (message "%s" (or dir "No .jshintrc found")))
    dir))

(defun dc-utils/jshintrc-get-or-create ()
  "Create a .jshintrc file in the current working directory if one does not exist."
  (interactive)
  (unless (file-exists-p ".jshintrc")
    (with-temp-file ".jshintrc"
      (insert "{\n  \"node\": true,\n  \"browser\": true,\n  \"esversion\": 6,\n  \"esnext\": true,\n  \"bitwise\": true,\n  \"camelcase\": true,\n  \"curly\": true,\n  \"eqeqeq\": true,\n  \"immed\": true,\n  \"indent\": 2,\n  \"latedef\": true,\n  \"newcap\": true,\n  \"noarg\": true,\n  \"quotmark\": \"single\",\n  \"regexp\": true,\n  \"undef\": true,\n  \"unused\": true,\n  \"strict\": true,\n  \"trailing\": true,\n  \"smarttabs\": true,\n  \"predef\": [\n    \"Promise\"\n  ]\n}\n"))))

(defun dc-utils/gitignore ()
  "Create a standard .gitignore file in the current directory if absent."
  (interactive)
  (unless (file-exists-p ".gitignore")
    (with-temp-file ".gitignore"
      (insert "**/#*.*#\n**/*.*~\n**/#*#\n**/*~\n\n**/target/\n**/*.class\n\n**/node_modules/\n\n.env\n\n.venv/\n\n__pycache__/\n*.pyc\n*.pyo\n*.pyd\n\nNOT-USED/\n"))))

;;; Package Management

(defun dc-utils/show-packages-considered-removable ()
  "Display packages that `package' considers removable."
  (interactive)
  (if-let* ((removable (package--removable-packages)))
      (message "Packages to delete: %d (%s)"
               (length removable)
               (mapconcat #'symbol-name removable " "))
    (message "No packages are 'removable'")))

(defun dc-utils/cleanup-stale-elpa-packages (&optional target-dir dry-run)
  "Remove older versions of timestamped package directories in TARGET-DIR.
By default operates on `package-user-dir'. When DRY-RUN is non-nil,
report what would be deleted without removing anything."
  (interactive
   (if current-prefix-arg
       (list (read-directory-name "Select directory: " package-user-dir)
             (y-or-n-p "Perform a dry-run? "))
     (list package-user-dir nil)))
  (setq target-dir (or target-dir package-user-dir))
  (let ((dir-map (make-hash-table :test 'equal))
        (regex "\\(.+\\)-\\([0-9]+\\(?:\\.[0-9]+\\)*\\)$")
        (deleted-count 0)
        (removed-from-load-path nil))
    (if (not (file-exists-p target-dir))
        (message "Target directory does not exist: %s" target-dir)
      (let ((matching-files (directory-files target-dir nil regex t)))
        (dolist (file matching-files)
          (let* ((full-path (expand-file-name file target-dir))
                 (module-name (progn (string-match regex file) (match-string 1 file)))
                 (timestamp (match-string 2 file))
                 (existing (gethash module-name dir-map)))
            (when (file-directory-p full-path)
              (if (or (null existing)
                      (version< (cdr existing) timestamp))
                  (puthash module-name (cons file timestamp) dir-map)))))

        (let ((kept-files (let (acc)
                            (maphash (lambda (_k v) (push (car v) acc)) dir-map)
                            acc)))
          (dolist (file matching-files)
            (let ((full-path (expand-file-name file target-dir)))
              (when (and (file-directory-p full-path)
                         (not (member file kept-files)))
                (let ((norm-path (directory-file-name full-path)))
                  (when (member norm-path load-path)
                    (push file removed-from-load-path))
                  (if dry-run
                      (message "[Dry-run] Would delete: %s" file)
                    (delete-directory full-path t)
                    (setq deleted-count (1+ deleted-count)))))))))

      (cond
       (dry-run
        (message "Dry-run complete. No files were actually deleted."))
       ((> deleted-count 0)
        (message "Cleanup complete: Removed %d stale directories." deleted-count)
        (when removed-from-load-path
          (warn "ACTIVE PATHS REMOVED: The following were in your load-path: %s. You should restart Emacs."
                (mapconcat #'identity removed-from-load-path ", "))))
       (t
        (when (called-interactively-p 'interactive)
          (message "No stale packages found. Everything is up to date.")))))))

;;; Calendar & Terminal Title

(defun dc-utils/display-full-year-calendar (&optional _arg)
  "Run python script to generate full year calendar and display with ANSI colors."
  (interactive "P")
  (let* ((buf-name "*Yearly Calendar*")
         (script-path (expand-file-name "~/bin/cal"))
         (python (or (executable-find "python") (executable-find "python3")))
         (calendar-output
          (when (and python (file-exists-p script-path))
            (with-temp-buffer
              (let ((exit-code (call-process python nil t nil script-path "-6")))
                (unless (zerop exit-code)
                  (user-error "Calendar script failed (exit %d): %s"
                              exit-code (string-trim (buffer-string))))
                (buffer-string))))))
    (when (or (null calendar-output) (string-empty-p calendar-output))
      (user-error "Cannot find calendar script at %s" script-path))
    (with-current-buffer (get-buffer-create buf-name)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert "\n\n")
        (insert (replace-regexp-in-string "^" " " calendar-output))
        (let ((ansi-color-apply-face-function
               (lambda (beg end face)
                 (letrec ((fix-face
                           (lambda (f)
                             (cond
                              ((equal f "blue1") "light sky blue")
                              ((listp f) (mapcar fix-face f))
                              (t f)))))
                   (put-text-property beg end 'face (funcall fix-face face))))))
          (ansi-color-apply-on-region (point-min) (point-max)))
        (setq-local show-trailing-whitespace nil)
        (setq buffer-read-only t)
        (view-mode 1)
        (setq-local minor-mode-overriding-map-alist
                    `((view-mode . ,(let ((map (make-sparse-keymap)))
                                      (set-keymap-parent map view-mode-map)
                                      (define-key map (kbd "g") #'dc-utils/display-full-year-calendar)
                                      map))))
        (display-line-numbers-mode -1)
        (setq-local cursor-type nil)
        (setq-local left-margin-width 4)
        (setq-local right-margin-width 4)))
    (unless (get-buffer-window buf-name)
      (switch-to-buffer buf-name))
    (when-let* ((win (get-buffer-window buf-name)))
      (set-window-margins win 4 4))))

(defun dc-utils/setup-calendar-advice ()
  "Override `calendar' with `dc-utils/display-full-year-calendar'."
  (advice-add 'calendar :override #'dc-utils/display-full-year-calendar))

(defun dc-utils--update-os-window-title (&optional frame)
  "Update terminal tab/window title to emacs: user@host via OSC sequences."
  (unless (display-graphic-p frame)
    (when-let* ((sysname-parts (string-split (system-name) "\\."))
                (sysname
                 (if (and (= (length sysname-parts) 4)
                          (string= (nth 2 sysname-parts) "googlers"))
                     "cloudtop"
                   (system-name)))
                (title (format "emacs: %s@%s" (user-login-name) sysname)))
      (send-string-to-terminal (format "\033]0;%s\007" title) frame))))

(defun dc-utils/setup-window-title-hook ()
  "Set the terminal window title now, on new tty frames, and on resume."
  (dc-utils--update-os-window-title)
  (add-hook 'after-make-frame-functions #'dc-utils--update-os-window-title)
  (add-hook 'suspend-resume-hook #'dc-utils--update-os-window-title))

(defun dc-utils/delete-stale-elc-files (&optional dir)
  "Delete stale .elc files under DIR (defaults to \"~/elisp\").
An .elc file is considered stale when its corresponding .el source exists
and has a newer modification time."
  (interactive "DDirectory: ")
  (let ((target-dir (or dir "~/elisp"))
        (deleted 0))
    (dolist (elc (directory-files-recursively target-dir "\\.elc\\'"))
      (let ((el (concat (file-name-sans-extension elc) ".el")))
        (when (and (file-exists-p el)
                   (file-newer-than-file-p el elc))
          (delete-file elc)
          (setq deleted (1+ deleted)))))
    (message "Deleted %d stale .elc %s in %s"
             deleted (if (= deleted 1) "file" "files") target-dir)))

(provide 'dc-utils)

;;; dc-utils.el ends here
