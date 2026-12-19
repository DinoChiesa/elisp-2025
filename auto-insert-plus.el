;;; auto-insert-plus.el --- extensions for auto-insert-mode -*- coding: utf-8; lexical-binding: t; -*-
;;
;; Author     : Dino Chiesa <dpchiesa@hotmail.com>
;; Created    : October 5, 2023
;; Version    : 1.0
;; Keywords   : template
;; URL        :
;; X-URL      :
;; Last-saved : <2026-December-18 17:33:36>

;;; Commentary:

;; Defines extensions to the built-in autoinsert.el

;;; Code:

(require 'autoinsert)

;; example:
;; (auto-insert-alist
;;  '(
;;    (("\\.\\([Hh]\\|hh\\|hpp\\)\\'" . "C / C++ header") . ["template.h" c++-mode my/autoinsert-yas-expand])
;;    (("\\.\\([C]\\|cc\\|cpp\\)\\'" . "C++ source") . ["template.cc" my/autoinsert-yas-expand])
;;    (("\\.sh\\'" . "Shell script") . ["template.sh" my/autoinsert-yas-expand])
;;    (("\\.el\\'" . "Emacs Lisp") . ["template.el" my/autoinsert-yas-expand])
;;    (("\\.pl\\'" . "Perl script") . ["template.pl" my/autoinsert-yas-expand])
;;    (("\\.pm\\'" . "Perl module") . ["template.pm" my/autoinsert-yas-expand])
;;    (("\\.py\\'" . "Python script") . ["template.py" my/autoinsert-yas-expand])
;;    (("[mM]akefile\\'" . "Makefile") . ["Makefile" my/autoinsert-yas-expand])
;;    (("\\.tex\\'" . "TeX/LaTeX") . ["template.tex" my/autoinsert-yas-expand]))
;;  )
;; )

(defvar aip/initial-dot-position nil
  "This variable defines, if not nil, the initial position of the dot.
It can be set by the @DOT@ pseudo-variable in a template." )


(defvar aip/expandos-alist
  '(( "@BASEFILENAME@"  (file-name-nondirectory buffer-file-name) )
    ( "@BASEFILENAMELESSEXTENSION@"
      (file-name-sans-extension
       (file-name-nondirectory buffer-file-name) ) )
    ( "@FILENAME@"      buffer-file-name )
    ( "@DATE@"          (current-time-string) )
    ( "@HOST@"          (or (getenv "HOST") (getenv "COMPUTERNAME") (system-name)))
    ( "@AUTHOR@"        (capitalize (or (getenv "USER") (getenv "USERNAME") user-login-name)))
    ( "@COMMENT-START@" (or comment-start "") )
    ( "@COMMENT-END@"   (or comment-end "") )
    ( "@DOT@"           (setq aip/initial-dot-position (match-beginning 0))
      "" )
    ( "@NIL@"           "" ) ;; for avoiding expansion of "last saved" in a Template

    ;; insert a file and expand its content. Things like FILENAME will
    ;; not be very useful.
    ( "@\\(INSERT\\|INSERTFILE\\)(\\(.+?\\))@"
      (let ((filename (match-string-no-properties 2)))
       (if (file-readable-p filename)
           (with-temp-buffer
             (insert-file-contents filename)
             (aip/expand-expandos)
             (buffer-substring-no-properties (point-min) (point-max)))
         (format "The file '%s' is not readable" filename))))

    ( "@ENV(\\(.+?\\))@" (let ((varname (match-string-no-properties 1)))
                          (or (getenv varname) varname)))

    ( "@@"              "@")

    ;; eg:  <ProjectGuid>{@LISP((dc-edit/uuid-gen))@}</ProjectGuid>
    ( "@LISP(\\(.*?\\))@" (let ((sexp (match-string-no-properties 1)))
                           (if sexp (eval (read sexp) t) "")))
    )
  "Alist of template expandos and forms producing their replacements.
Each element has the shape (REGEXP LISP-CODE ...).")


(defun aip/expand-expandos ()
  "Evaluate and expand all expandos in the current buffer.
Expandos are defined in `aip/expandos-alist'; each matching @KEYWORD@
is replaced by the string produced by its associated forms."
  (interactive)
  (goto-char (point-min))
  (let ((number-of-expanded-variables 0)
        (aip/initial-dot-position nil))
    (while (search-forward "@" nil t)
      (backward-char 1)
      (let ((l aip/expandos-alist))
        (while (consp l)
          (let ((regexp (car (car l)))
                (forms (cdr (car l))) )
            (setq l (cdr l))
            ;; Search if it is a known variable
            (if (looking-at regexp)
                (let ((new (save-match-data (eval (cons 'progn forms)))))
                  (replace-match new t t)
                  (setq number-of-expanded-variables
                        (1+ number-of-expanded-variables))
                  (setq l nil))
              (if (null l)
                  (forward-char 1) ) ) ) )))

    (when aip/initial-dot-position
      (goto-char aip/initial-dot-position))
    (message "Note: %s variable(s) expanded."
             number-of-expanded-variables ) ) )

(defvar aip/--extra-alist nil
  "Explicit template entries last passed to `aip/configure-templates'.")

(defun aip/fixup-auto-insert-alist (alist)
  "Transform ALIST into entries suitable for `auto-insert-alist'.
Converts each (PATTERN . FILENAME) pair into
\(PATTERN . [FILENAME aip/expand-expandos])."
  (mapcar (lambda (item) (cons (car item) (vector (cdr item) 'aip/expand-expandos)))
          alist))

(defun aip/--directory-template-alist (dir)
  "Scan DIR for files named `Template.<ext>' and return (REGEXP . FILE) pairs."
  (when (and dir (file-directory-p dir))
    (let ((entries nil))
      (dolist (file (directory-files dir nil "\\`Template\\.[^.]+\\'"))
        (let ((ext (substring file (length "Template."))))
          (push (cons (concat "\\." (regexp-quote ext) "\\'") file) entries)))
      (nreverse entries))))

(defun aip/configure-templates (&optional extra-alist explicit-only)
  "Populate `auto-insert-alist' from EXTRA-ALIST and `auto-insert-directory'.
Unless EXPLICIT-ONLY is non-nil, files named `Template.<ext>' in
`auto-insert-directory' are added automatically, with EXTRA-ALIST
taking precedence on duplicate patterns.  Interactively, reuses the
last EXTRA-ALIST; with a prefix argument, skips scanning the directory."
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
    (setq auto-insert-alist (aip/fixup-auto-insert-alist combined))
    (when (called-interactively-p 'interactive)
      (message "Configured %d auto-insert template(s)." (length auto-insert-alist)))
    auto-insert-alist))


(provide 'auto-insert-plus)

;;; auto-insert-plus.el ends here
