;;; rego-mode.el --- A major mode for rego language -*- lexical-binding: t -*-

;; Copyright (C) 2020 Sibi Prabakaran, slightly modified!

;; Author: Sibi Prabakaran <sibi@psibi.in>
;; Maintainer: Sibi Prabakaran <sibi@psibi.in>
;; Keywords: languages
;; Version: 20250228
;; Package-Requires: ((emacs "24.4"))
;; URL: https://github.com/psibi/rego-mode

;; This file is not part of GNU Emacs.

;; This file is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;; This file is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; A major mode for editing Rego file (See
;; https://www.openpolicyagent.org/docs/latest/policy-language/ to learn more) in Emacs.
;;
;; Some of its major features include:
;;
;;  - syntax highlighting (font lock),
;;
;;  - Basic indentation, raw and normal string support
;;
;;  - Automatic formatting on save (configurable)
;;
;;  - REPL support
;;
;;; Code:

(require 'comint)
;;(require 'reformatter)

(defvar rego-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-b") 'rego-repl-show)
    ;; (define-key map (kbd "C-c C-f") 'rego-format-buffer)
    map)
  "Keymap for using `rego-mode'.")

(defgroup rego nil
  "Major mode for editing rego files"
  :group 'languages
  :prefix "rego-"
  :link '(url-link :tag "Site" "https://github.com/psibi/rego-mode")
  :link '(url-link :tag "Repository" "https://github.com/psibi/rego-mode"))

(defcustom rego-format-at-save t
  "If non-nil, the Rego buffers will be formatted after each save."
  :type 'boolean
  :group 'rego
  :safe 'booleanp)

;; https://www.openpolicyagent.org/docs/latest/policy-reference/#grammar

;; define several category of keywords
(defvar rego-mode-keywords (regexp-opt '("default" "not" "package" "import" "as" "with" "else" "some" "in" "every" "if" "contains") 'symbols))
(defconst rego-mode-constants (regexp-opt '("true" "false" "null") 'symbols))
(defconst rego-mode-numerals "\\_<[+-]?[0-9]+\\_>")
(defconst rego-mode-doubles "\\_<[+-]?[0-9]+\\.[0-9]+\\_>")
(defconst rego-mode-operators (regexp-opt '("==" "!=" "<" ">" "<=" ">=" "+" "-" "*" "/" "&" "|" "=" ":=")))
(defconst rego-mode-variables "\\([a-zA-Z][][a-zA-Z0-9_]*\\)[[:space:]]*= ")
(defconst rego-mode-restricted-variables "\\([a-zA-Z][a-zA-Z0-9_]*\\)[[:space:]]*:= ")
(defconst rego-mode-rule-head "\\([^:=\n\t].*[^=]\\)[[:space:]]{")
(defconst rego-mode-expr-call "\\([a-zA-Z][a-zA-Z0-9_]*\\)(")

(defconst rego-mode-font-lock-keywords
  `( ;; Keywords first so Rego v1 words like `if' and `contains' are not
     ;; swallowed by `rego-mode-rule-head'.
    (,rego-mode-keywords . font-lock-keyword-face)
    (,rego-mode-constants . font-lock-constant-face)
    (,rego-mode-expr-call . (1 font-lock-function-name-face))
    (,rego-mode-operators . font-lock-builtin-face)
    (,rego-mode-variables . (1 font-lock-variable-name-face))
    (,rego-mode-restricted-variables . (1 font-lock-variable-name-face))
    (,rego-mode-rule-head . (1 font-lock-variable-name-face))
    (,rego-mode-doubles . font-lock-constant-face)
    (,rego-mode-numerals . font-lock-constant-face)))

;; Create the syntax table for this mode.
(defvar rego-mode-syntax-table
  (let ((st (make-syntax-table)))
    (modify-syntax-entry ?\[  "(]" st)
    (modify-syntax-entry ?\]  ")[" st)
    (modify-syntax-entry ?\( "()" st)
    (modify-syntax-entry ?\) ")(" st)
    (modify-syntax-entry ?{  "(}" st)
    (modify-syntax-entry ?}  "){" st)
    (modify-syntax-entry ?\"  "\"" st)
    (modify-syntax-entry ?`  "\"" st)
    (modify-syntax-entry ?#  "<" st)
    (modify-syntax-entry ?\n  ">" st)
    ;; End
    st)
  "Syntax table used while in `rego-mode'.")

;; Automatically use rego-mode for .rego files.
;;;###autoload
(add-to-list 'auto-mode-alist '("\\.rego\\'" . rego-mode))

;; The main mode functions
;;;###autoload
(define-derived-mode rego-mode prog-mode
  "Rego"
  "Major mode for editing Rego files."
  :group 'rego
  :keymap rego-mode-map
  :syntax-table rego-mode-syntax-table
  (setq-local font-lock-defaults '(rego-mode-font-lock-keywords))
  (setq-local comment-start "# ")
  (setq-local comment-start-skip "# *")
  (setq-local comment-end "")

  ;; 20250301-2210
  ;; The following is better handled by a general-purpose reformatting
  ;; framework like apheleia.
  ;; ;; (when (and (fboundp 'rego-format-on-save-mode) rego-format-at-save)
  ;; ;;   (rego-format-on-save-mode))

  )

(defcustom rego-opa-command "opa"
  "Command used to normalize Rego files.
Should be opa or the complete path to your opa executable,
  e.g.: /home/sibi/.local/bin/opa"
  :type 'file
  :group 'rego
  :safe 'stringp)

(defcustom rego-format-arguments '("fmt")
  "List of arguments for the formatter, e.g. \\='(\"--ascii\")."
  :type '(repeat string)
  :group 'rego
  :safe 'listp)

;; (reformatter-define rego-format
;;                     :program rego-opa-command
;;                     :args rego-format-arguments
;;                     :group 'rego
;;                     :lighter " OpaFmt")

;; REPL
(defcustom rego-repl-executable "opa"
  "Location of rego-repl command."
  :type 'file
  :group 'rego
  :safe 'stringp)

(defcustom rego-repl-arguments '("run")
  "List of arguments passed to the Rego REPL executable."
  :type '(repeat string)
  :group 'rego
  :safe 'listp)

(defconst rego-prompt-regexp "> ")

(define-derived-mode rego-repl-mode comint-mode "Rego-REPL"
  "Interactive prompt for Rego."
  (setq-local comint-prompt-regexp rego-prompt-regexp)
  (setq-local comint-prompt-read-only t))

(defun rego-repl-show ()
  "Load the Rego-REPL."
  (interactive)
  (pop-to-buffer-same-window
   (get-buffer-create "*Rego-REPL*"))
  (unless (comint-check-proc (current-buffer))
    (rego--make-repl-in-buffer (current-buffer) rego-repl-arguments)
    (rego-repl-mode)))

(defun rego-repl-with-data (data-file)
  "Start the Rego REPL preloaded with DATA-FILE."
  (interactive "fEnter data file: ")
  (pop-to-buffer-same-window
   (get-buffer-create "*Rego-Data-REPL*"))
  (unless (comint-check-proc (current-buffer))
    (rego--make-repl-in-buffer (current-buffer) (append rego-repl-arguments (list data-file)))
    (rego-repl-mode)))

(defun rego--make-repl-in-buffer (buffer rego-repl-args)
  "Make Rego Repl in BUFFER.
Optionally accepts REGO-REPL-ARGS which will be passed to the
repl executable."
  (apply #'make-comint-in-buffer (append (list "Rego-REPL" buffer rego-repl-executable '()) rego-repl-args)))

;; Provide ourselves:
(provide 'rego-mode)

;; Local Variables:
;; coding: utf-8
;; End:

;;; rego-mode.el ends here
