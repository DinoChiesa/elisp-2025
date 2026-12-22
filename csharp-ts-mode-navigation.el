;;; csharp-ts-mode-navigation.el --- define some helpers for navigating in csharp-ts-mode -*- coding: utf-8; lexical-binding: t; -*-
;;
;; Author: Dino Chiesa
;; Created: Sunday, 29 December 2024, 00:34
;; Package-Requires: ((emacs "29.1"))
;; URL:
;; X-URL:
;; Version: 2024.12.29
;; Keywords: csharp treesit
;; License: Apache 2.0

;;; Commentary:

;; This package provides Code navigation fns for `csharp-ts-mode', built on
;; `treesit-beginning-of-thing' and `treesit-end-of-thing'.
;;
;; `csharp-ts-mode' is a treesitter mode, which means it will build an Abstract Syntax
;; Tree (AST) via treesit.el and a language-specific tree-sitter grammar. By linking the
;; nodes in the AST to positions in the code buffer, it is possible to navigate cleanly
;; through the code, jumping to the top of the class, bottom of the enclosing method,
;; and so on.  These helper methods facilitate that.

;; To install, place this .el file in your load path and specify this in your init file:
;;
;; (use-package csharp-ts-mode-navigation
;;   :hook (csharp-ts-mode . ctsn/setup))
;;
;; By default it configures `treesit-defun-type-regexp' (used by Emacs's built-in
;; C-M-a / C-M-e defun navigation) to include lambdas as well as methods/types,
;; and adds dedicated method/class bindings in `csharp-ts-mode' buffers:
;;
;;   C-<     ctsn/beginning-of-method
;;   C->     ctsn/end-of-method
;;   C-M-<   ctsn/beginning-of-class
;;   C-M->   ctsn/end-of-class

;;; Code:

(require 'treesit)

(defconst ctsn--method-node-types
  '("method_declaration"
    "constructor_declaration"
    "local_function_statement")
  "Tree-sitter node types for C# methods and local functions.")

(defconst ctsn--class-node-types
  '("class_declaration"
    "struct_declaration"
    "record_declaration"
    "interface_declaration"
    "enum_declaration")
  "Tree-sitter node types for C# type declarations.")

(defconst ctsn--method-regexp
  (concat "\\`" (regexp-opt ctsn--method-node-types) "\\'")
  "Regexp matching C# method node types for method navigation commands.")

(defconst ctsn--class-regexp
  (concat "\\`" (regexp-opt ctsn--class-node-types) "\\'")
  "Regexp matching C# type declaration node types for class navigation commands.")

(defconst ctsn--defun-regexp
  (concat "\\`"
          (regexp-opt (append '("lambda_expression")
                              ctsn--method-node-types
                              ctsn--class-node-types))
          "\\'")
  "Regexp matching C# defun node types for `C-M-a' / `C-M-e'.
Includes `lambda_expression' intentionally so `C-M-a'/`C-M-e' step through
lambdas as well as methods, while `C-<'/`C->' jump strictly between methods.")

(defun ctsn/navigate-to-thing (node-type-regexp &optional want-end arg)
  "Move to the beginning (or end if WANT-END) of a node matching NODE-TYPE-REGEXP.
ARG is the repeat count (default 1), passed to `treesit-beginning-of-thing'
or `treesit-end-of-thing'."
  (let ((count (or arg 1)))
    (if want-end
        (treesit-end-of-thing node-type-regexp count)
      (treesit-beginning-of-thing node-type-regexp count))))

(defun ctsn/beginning-of-method (&optional arg)
  "Move backward to the beginning of a method, constructor, or local function.
With prefix ARG, do it that many times.  Unlike `treesit-beginning-of-defun',
this skips lambda expressions.  See also `ctsn/end-of-method'."
  (interactive "^p")
  (ctsn/navigate-to-thing ctsn--method-regexp nil arg))

(defun ctsn/end-of-method (&optional arg)
  "Move forward to the end of a method, constructor, or local function.
With prefix ARG, do it that many times.  Skips lambda expressions.
See also `ctsn/beginning-of-method', `ctsn/beginning-of-class', and
`ctsn/end-of-class'."
  (interactive "^p")
  (ctsn/navigate-to-thing ctsn--method-regexp t arg))

(defun ctsn/beginning-of-class (&optional arg)
  "Move backward to the beginning of a class, struct, record, interface, or enum.
With prefix ARG, do it that many times.  See also `ctsn/end-of-class' and
`ctsn/beginning-of-method'."
  (interactive "^p")
  (ctsn/navigate-to-thing ctsn--class-regexp nil arg))

(defun ctsn/end-of-class (&optional arg)
  "Move forward to the end of a class, struct, record, interface, or enum.
With prefix ARG, do it that many times.  See also `ctsn/beginning-of-class'
and `ctsn/end-of-method'."
  (interactive "^p")
  (ctsn/navigate-to-thing ctsn--class-regexp t arg))

(defvar csharp-ts-mode-map)

(with-eval-after-load 'csharp-mode
  (keymap-set csharp-ts-mode-map "C-<" #'ctsn/beginning-of-method)
  (keymap-set csharp-ts-mode-map "C->" #'ctsn/end-of-method)
  (keymap-set csharp-ts-mode-map "C-M-<" #'ctsn/beginning-of-class)
  (keymap-set csharp-ts-mode-map "C-M->" #'ctsn/end-of-class))

(defun ctsn/setup ()
  "Configure tree-sitter defun navigation for `csharp-ts-mode'."
  ;; Design decision (Option A): include `lambda_expression' in
  ;; `treesit-defun-type-regexp' with the default `nested' tactic so C-M-a /
  ;; C-M-e navigate lambdas as well as methods/types, while C-< / C-> jump
  ;; strictly between methods (skipping lambdas).  Emacs 30+ automatically
  ;; remaps `beginning-of-defun' / `end-of-defun' (C-M-a / C-M-e) to the
  ;; treesit equivalents when `treesit-defun-type-regexp' is set.
  (setq-local treesit-defun-type-regexp ctsn--defun-regexp))

(provide 'csharp-ts-mode-navigation)

;;; csharp-ts-mode-navigation.el ends here
