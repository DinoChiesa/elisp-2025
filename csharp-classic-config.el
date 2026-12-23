;;; csharp-classic-config.el --- Legacy cc-mode csharp-mode configuration -*- lexical-binding: t; -*-
;;
;; Author: Dino Chiesa
;; Created: 2026-12-23
;; Keywords: languages, csharp
;;
;;; Commentary:
;;
;; Extracted from emacs.el on 2026-12-23.
;;
;; Emacs 29+ ships two C# major modes in `csharp-mode.el':
;; - `csharp-ts-mode' (tree-sitter, inheriting from `prog-mode'), which is
;;   what `.cs' files use now along with Eglot and CSharpier.
;; - `csharp-mode' (classic `cc-mode'-based), which is no longer used for
;;   normal `.cs' editing.
;;
;; Rather than deleting the classic `cc-mode' style (`myC#Style'), custom
;; string-continuation indentation logic, and `csharp-mode-hook' setup
;; outright, they live here so `emacs.el' stays focused on `csharp-ts-mode'.
;; This module is autoloaded via `dino-csharp-mode-fn' if `M-x csharp-mode'
;; is ever invoked, and can also be loaded manually with
;; `M-x load-library RET csharp-classic-config'.

;;; Code:

(require 'cc-mode)
(require 'csharp-mode)
(require 'hideshow)

(defvar hs-isearch-open)
(declare-function apheleia-mode "apheleia" (&optional arg))
(declare-function dc-edit/indent-buffer "dc-edit" ())
(declare-function flycheck-mode "flycheck" (&optional arg))
(declare-function yas-minor-mode "yasnippet" (&optional arg))

;; 20250629-1039 - I am not sure, but I think csharpier and eglot
;; kinda solve this formatting thing, and I probably don't need this.
;; Need to test it.
(c-add-style
 "myC#Style"
 '("C#"  ; this must be defined elsewhere
   (c-basic-offset . 4)
   (c-echo-syntactic-information-p . t)
   (c-comment-only-line-offset . (0 . 0))
   (c-offsets-alist . ((c                     . c-lineup-C-comments)
                       (namespace-open        . 0)
                       (namespace-close       . 0)
                       (innamespace           . +)
                       (class-open            . 0)
                       (class-close           . 0)
                       (inclass               . +)
                       (block-open            . 0)  ;; eg, open a block under a function name or if stmt;
                       ;; want this to be flush with prev line.
                       (arglist-cont          . +)
                       (substatement-open     . 0)  ;; I think this is for a try {} or if{} or etc. why this is not block open, I don't know!
                       (defun-open            . 0)  ;; method defn? (but no!)
                       (defun-block-intro     . +)  ;;0 ; block within a function????
                       (inline-open           . 0)  ;; eg, opening a function? ??
                       (statement-block-intro . +)  ;; unknown what this is
                       (brace-list-open       . 0)  ;; list open (like an enum, array initializer)
                       (brace-list-intro      . +)  ;; first item in the list
                       (brace-list-entry      . 0)  ;; subsequent items in the list
                       (brace-list-close      . 0)  ;; list close
                       (cpp-macro             . (csharp-lineup-region 0))    ;; align region/endregion
                       ;;(cpp-macro             . (csharp-lineup-if-and-region 0))    ;; align region/endregion and if/else/endif
                       (statement-cont        . (dinoch-csharp-lineup-string-continuations +))
                       ))))

;; Aligns long strings broken across multiple lines.
;; Also aligns attributes preceding methods or classes,
;; and aligns the lines following attributes.
;; need this in the styles list:
;;      (statement-cont . (dinoch-csharp-lineup-string-cont +))
(defun dinoch-csharp-lineup-string-continuations (langelem)
  "Like `c-lineup-string-cont' but works with csharp string continuations."
  (let ((original-point (point))
        (string-decl-regex
         (concat "\\(\\(public\\|private\\|protected\\)[ \t\n\r\f\v]+\\)?"
                 "\\(string\\|var\\)[ \t\n\r\f\v]+"
                 "\\([[:alpha:]_][[:alnum:]_]*\\)"
                 "[ \t\n\r\f\v]*"
                 "="
                 "[ \t\n\r\f\v]*"
                 "@?\"")))
    (save-excursion
      (cond
       ;; Case 1: declaration of a literal string.
       ((progn
          (goto-char (cdr langelem))
          (looking-at string-decl-regex))
        (goto-char (1- (match-end 0)))
        (vector (current-column)))

       ;; Case 2a: declaration of a literal string, not at the top of the class.
       ;;          on the first line of the continuation, or where the previous
       ;;          line of the continuation begins with an immediate string.
       ;;
       ;; Like this:
       ;;
       ;;   void Method1()
       ;;   {
       ;;   }
       ;;
       ;;   private string Foo = "djdkdj" +
       ;;
       ;;
       ;; For some reason, cc-mode gives us the langelem that belongs to the
       ;; Method1, not to Foo.??
       ;;
       ;; So, hack it.
       ;;
       ((progn
          (goto-char original-point)
          (back-to-indentation)
          (c-backward-syntactic-ws)
          (back-to-indentation)
          (or
           (looking-at string-decl-regex)
           (looking-at "@?\"")))
        (goto-char (if (eq (char-after (match-beginning 0)) ?@)
                       (match-beginning 0)
                     (1- (match-end 0))))
        (vector (current-column)))

       ;; Case 2b: declaration of a literal string, not at the top of the class,
       ;;          where the previous line of the continuation begins with
       ;;          a symbol name or an integer.
       ;;
       ;; Like this:
       ;;
       ;;   void Method1()
       ;;   {
       ;;   }
       ;;
       ;;   private string Foo = "djdkdj" +
       ;;                        "zoweee" +
       ;;
       ((progn
          (goto-char original-point)
          (back-to-indentation)
          (c-backward-syntactic-ws)
          (back-to-indentation)
          (or
           (looking-at "\\([[:alpha:]_][[:alnum:]_]*\\)[ \t\n\r\f\v]*\\+")
           (looking-at "\\([0-9]+\\)[ \t\n\r\f\v]*\\+")))
        (goto-char (match-beginning 0))
        (vector (current-column)))

       ;; case 3: use of a literal string
       ((progn
          (goto-char (cdr langelem))
          (looking-at "@?\""))
        (goto-char (match-beginning 0))
        (vector (current-column)))

       (t nil)))))

(keymap-set csharp-mode-map "ESC C-R" #'indent-region)
(keymap-set csharp-mode-map "ESC #"   #'dc-edit/indent-buffer)
(keymap-set csharp-mode-map "C-c C-w" #'compare-windows)
(keymap-set csharp-mode-map "C-c >"   #'hs-hide-block)
(keymap-set csharp-mode-map "C-c <"   #'hs-show-block)

;;;###autoload
(defun dino-csharp-mode-fn ()
  "Function that runs when classic `csharp-mode' is initialized for a buffer."
  (c-set-style "myC#Style")
  (setq c-basic-offset 2) ;; width of one indent level
  (apheleia-mode)
  (yas-minor-mode)

  (require 'flycheck)
  (flycheck-mode)

  ;; for hide/show support
  (hs-minor-mode 1)
  (setq hs-isearch-open t)

  ;; never convert leading spaces to tabs:
  ;; (setting this variable automatically makes it local)
  (setq indent-tabs-mode nil)

  (message "dino-csharp-mode-fn: done."))

(provide 'csharp-classic-config)

;;; csharp-classic-config.el ends here
