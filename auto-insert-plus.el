;;; auto-insert-plus.el --- extensions for auto-insert-mode -*- coding: utf-8; lexical-binding: t; -*-
;;
;; Author     : Dino Chiesa <dpchiesa@hotmail.com>
;; Created    : October 5, 2023
;; Version    : 1.0
;; Keywords   : template
;; Last-saved : <2026-December-18 17:33:36>

;;; Commentary:

;; Extensions to the built-in `autoinsert' library providing:
;;
;; 1. Template expando substitution (`aip/expand-expandos' and
;;    `aip/expandos-alist'): replaces `@KEYWORD@' placeholders in newly
;;    inserted templates, including filename parts (`@FILENAME@',
;;    `@BASEFILENAME@', `@BASEFILENAMELESSEXTENSION@'), metadata
;;    (`@DATE@', `@HOST@', `@AUTHOR@', `@COMMENT-START@', `@COMMENT-END@'),
;;    cursor placement (`@DOT@'), literal escape (`@@', `@NIL@'),
;;    environment lookup (`@ENV(VAR)@'), nested file inclusion
;;    (`@INSERT(FILE)@' / `@INSERTFILE(FILE)@'), and arbitrary Emacs Lisp
;;    evaluation (`@LISP(SEXP)@').
;;
;; 2. Convention-based template registration (`aip/configure-templates'):
;;    scans `auto-insert-directory' for files named `Template.<ext>'
;;    (skipping multi-dot names such as `Template.old.htm'), merges any
;;    explicit `(PATTERN . FILENAME)' overrides, and configures
;;    `auto-insert-alist' so each template runs `aip/expand-expandos'
;;    after insertion.
;;
;; Example setup:
;;
;;   (use-package autoinsert
;;     :config
;;     (require 'auto-insert-plus)
;;     (auto-insert-mode 1)
;;     (setq auto-insert-query nil
;;           auto-insert-directory "~/elisp/auto-insert-content")
;;     (aip/configure-templates
;;      '(("\\.cmd\\'"      . "Template.bat")
;;        ("[Mm]akefile\\'" . "Template.makefile"))))

;;; Code:

(require 'autoinsert)

(defvar aip/--initial-dot-position nil
  "Internal dynamic state recording point set by `@DOT@' during expansion.
Dynamically bound to nil by `aip/expand-expandos'.")

(defvar aip/expandos-alist
  '(("@BASEFILENAME@"
     (if buffer-file-name (file-name-nondirectory buffer-file-name) ""))
    ("@BASEFILENAMELESSEXTENSION@"
     (if buffer-file-name
         (file-name-sans-extension (file-name-nondirectory buffer-file-name))
       ""))
    ("@FILENAME@"      (or buffer-file-name ""))
    ("@DATE@"          (current-time-string))
    ("@HOST@"          (or (getenv "HOST") (getenv "COMPUTERNAME") (system-name)))
    ("@AUTHOR@"        (capitalize (or (getenv "USER") (getenv "USERNAME") user-login-name)))
    ("@COMMENT-START@" (or comment-start ""))
    ("@COMMENT-END@"   (or comment-end ""))
    ("@DOT@"
     (setq aip/--initial-dot-position (match-beginning 0))
     "")
    ("@NIL@"           "") ;; for avoiding expansion of "last saved" in a Template

    ;; insert a file and expand its content. Things like FILENAME will
    ;; not be very useful.
    ("@\\(INSERT\\|INSERTFILE\\)(\\(.+?\\))@"
     (let* ((filename (match-string-no-properties 2))
            (candidate (and auto-insert-directory
                            (expand-file-name filename auto-insert-directory)))
            (resolved (cond
                       ((file-readable-p filename) filename)
                       ((and candidate (file-readable-p candidate)) candidate))))
       (if resolved
           (with-temp-buffer
             (insert-file-contents resolved)
             (aip/expand-expandos)
             (buffer-substring-no-properties (point-min) (point-max)))
         (format "The file '%s' is not readable" filename))))

    ("@ENV(\\(.+?\\))@"
     (let ((varname (match-string-no-properties 1)))
       (or (getenv varname) varname)))

    ("@@"              "@")

    ;; eg:  <ProjectGuid>{@LISP((dc-edit/uuid-gen))@}</ProjectGuid>
    ("@LISP(\\(.*?\\))@"
     (let ((sexp (match-string-no-properties 1)))
       (if (string-empty-p sexp) "" (eval (read sexp) t)))))
  "Alist of template expandos and forms producing their replacements.
Each element has the shape (REGEXP LISP-CODE ...).  LISP-CODE is
evaluated via `progn' with REGEXP's match data active and should
produce a string (nil becomes \"\"; other values are formatted).")

(defun aip/expand-expandos ()
  "Evaluate and expand all expandos in the current buffer.
Expandos are defined in `aip/expandos-alist'; each matching @KEYWORD@
is replaced by the string produced by its associated forms.  If `@DOT@'
appears in the buffer, point is moved to its position afterward."
  (interactive)
  (goto-char (point-min))
  (let ((expanded-count 0)
        (aip/--initial-dot-position nil)
        (case-fold-search nil))
    (while (search-forward "@" nil t)
      (backward-char 1)
      (unless (catch 'matched
                (dolist (entry aip/expandos-alist)
                  (when (looking-at (car entry))
                    (let* ((raw (save-match-data (eval (cons 'progn (cdr entry)) t)))
                           (new (cond ((stringp raw) raw)
                                      ((null raw) "")
                                      (t (format "%s" raw)))))
                      (replace-match new t t)
                      (setq expanded-count (1+ expanded-count))
                      (throw 'matched t)))))
        (forward-char 1)))
    (when aip/--initial-dot-position
      (goto-char aip/--initial-dot-position))
    (message "Note: %d variable(s) expanded." expanded-count)))

(defvar aip/--extra-alist nil
  "Explicit template entries last passed to `aip/configure-templates'.")

(defun aip/--fixup-auto-insert-alist (alist)
  "Transform ALIST into entries suitable for `auto-insert-alist'.
Converts each (PATTERN . FILENAME) pair into
\(PATTERN . [FILENAME aip/expand-expandos])."
  (mapcar (lambda (item) (cons (car item) (vector (cdr item) 'aip/expand-expandos)))
          alist))

(defun aip/--directory-template-alist (dir)
  "Scan DIR for `Template.<ext>' files and return (REGEXP . FILE) pairs.
Multi-dot filenames such as `Template.old.htm' are skipped.  Return
nil if DIR is nil or does not exist."
  (when (and dir (file-directory-p dir))
    (let ((entries nil))
      (dolist (file (directory-files dir nil "\\`Template\\.[^.]+\\'"))
        (let ((ext (substring file (length "Template."))))
          (push (cons (concat "\\." (regexp-quote ext) "\\'") file) entries)))
      (nreverse entries))))

(defun aip/configure-templates (&optional extra-alist explicit-only)
  "Replace `auto-insert-alist' from EXTRA-ALIST and `auto-insert-directory'.
Unless EXPLICIT-ONLY is non-nil, files named `Template.<ext>' in
`auto-insert-directory' are added automatically, with EXTRA-ALIST
taking precedence on duplicate patterns.  Interactively, reuses the
last EXTRA-ALIST; with a prefix argument, skips scanning the directory.
Return the new value of `auto-insert-alist'."
  (interactive (list aip/--extra-alist current-prefix-arg))
  (setq aip/--extra-alist extra-alist)
  (let* ((implicit (unless explicit-only
                     (aip/--directory-template-alist auto-insert-directory)))
         (deduped-implicit
          (delq nil
                (mapcar (lambda (entry)
                          (unless (assoc (car entry) extra-alist)
                            entry))
                        implicit)))
         (combined (append extra-alist deduped-implicit)))
    (setq auto-insert-alist (aip/--fixup-auto-insert-alist combined))
    (when (called-interactively-p 'interactive)
      (message "Configured %d auto-insert template(s)." (length auto-insert-alist)))
    auto-insert-alist))


(provide 'auto-insert-plus)

;;; auto-insert-plus.el ends here
