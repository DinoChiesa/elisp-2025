;;; elisp-fix-indent.el --- Better plist and quoted-list indentation for Elisp  -*- coding: utf-8; lexical-binding: t; -*-
;;
;; Author: Dino Chiesa (adapted from Fuco1's lisp-indent-function pattern)
;; Version: 0.2
;; Keywords: utility, lisp

;;; Commentary:
;;
;; Lightweight `lisp-indent-function' wrapper for `emacs-lisp-mode' that
;; indents quoted/backquoted lists and keyword-led plists cleanly without
;; overriding `calculate-lisp-indent'.
;;
;; Usage in `emacs-lisp-mode-hook':
;;   (setq-local lisp-indent-function #'efi/lisp-indent-function)

;;; Code:

(defun efi/lisp-indent-function (indent-point state)
  "Indent quoted/backquoted lists and keyword-led plists cleanly.
Delegates all other forms to `lisp-indent-function'."
  (let ((containing-sexp (elt state 1)))
    (if (and containing-sexp
             (save-excursion
               (goto-char (1+ containing-sexp))
               (skip-chars-forward " \t")
               (or
                ;; Keyword-led plist, e.g. (:url "..." :rev :newest)
                (eq (char-after) ?:)
                ;; Quoted or backquoted list, e.g. '(a 1 b 2)
                (memq (char-before containing-sexp) '(?' ?`)))))
        (save-excursion
          (goto-char (1+ containing-sexp))
          (skip-chars-forward " \t")
          (current-column))
      (lisp-indent-function indent-point state))))

(provide 'elisp-fix-indent)

;;; elisp-fix-indent.el ends here
