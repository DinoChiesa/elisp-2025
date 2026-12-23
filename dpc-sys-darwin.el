;;; dpc-sys-darwin.el --- functions for MacOS, for Dino. -*- coding: utf-8; lexical-binding: t; -*-
;;
;; Author: Dino Chiesa
;; Created: Saturday,  5 April 2025, 20:28
;; Version: 2025.04.05
;; Keywords: utility
;; License: New BSD

;;; Commentary:
;;
;; macOS-specific Emacs configuration:
;; - `dpcmac/open-in-finder' (bound to <f8>): open `default-directory' in Finder.
;; - PATH setup via `path-helper'.
;; - GNU `gls' detection for `dired' (with `ls-lisp' fallback).
;; - GUI font and initial frame sizing.
;; - `agent-shell' Antigravity ACP command override (`/usr/local/bin/jetski').

;;; Code:

(require 'cl-lib)

(defun dpcmac/open-in-finder ()
  "Open `default-directory' in macOS Finder."
  (interactive)
  (when (file-remote-p default-directory)
    (user-error "Cannot open remote directory in Finder: %s" default-directory))
  (call-process "open" nil 0 nil (expand-file-name default-directory)))
(keymap-global-set "<f8>" #'dpcmac/open-in-finder)


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Set the path correctly on MacOS, based on /etc/paths.d .
;; I am unsure whether this helps on linux or Windows, I've never
;; examined it closely. I have my own dino/fixup-exec-path fn that
;; seems to work for me, see below.
(use-package path-helper
  :ensure t
  :config
  (path-helper-setenv "PATH"))



;; Not sure any of this is necessary. It seems to just work without any
;; of this customization. Maybe this is legacy from very old emacs.

;; (setq select-enable-clipboard t)
;; (defun copy-from-osx ()
;;   (shell-command-to-string "pbpaste"))
;;
;; (defun paste-to-osx (text &optional push)
;;   (let ((process-connection-type nil))
;;     (let ((proc (start-process "pbcopy" "*Messages*" "pbcopy")))
;;       (process-send-string proc text)
;;       (process-send-eof proc))))
;;
;; (setq interprogram-cut-function 'paste-to-osx)
;; (setq interprogram-paste-function 'copy-from-osx)

;; The builtin ls on macos does not support --group-directories-first flag,
;; which apparently can cause "Listing directory failed but ‘access-file’" when
;; using dired.  This supposedly fixes it. But requires a homebrew gls.

(if-let* ((gls (or (executable-find "gls")
                   (cl-find-if #'file-executable-p
                               '("/opt/homebrew/bin/gls"
                                 "/opt/homebrew/opt/coreutils/bin/gls"
                                 "/usr/local/bin/gls"
                                 "/usr/local/opt/coreutils/bin/gls"
                                 "/opt/local/bin/gls")))))
    (setq insert-directory-program gls)
  (message "Did not find gls; consider brew install coreutils")
  ;; Alternative: just use lisp code to get the directory listings. This is
  ;; slower, but it is functional.
  (require 'ls-lisp)
  (setq ls-lisp-use-insert-directory-program nil))


(defun dpcmac/font-available-p (font-name)
  "Return t if FONT-NAME is available on the current GUI display."
  (and (display-graphic-p)
       (if (find-font (font-spec :name font-name)) t nil)))

(when (display-graphic-p)
  (let ((fonts '("IBM Plex Mono" "JetBrains Mono" "Menlo")))
    (cl-loop for font in fonts
             when (dpcmac/font-available-p font)
             return (set-face-attribute 'default nil :family font :height 120 :weight 'normal)))

  (when (dpcmac/font-available-p "Apple Color Emoji")
    (set-fontset-font t 'emoji (font-spec :family "Apple Color Emoji") nil 'prepend)))


(setq initial-frame-alist
      '((top . 10) (left . 10)
        (height . 42) (width . 148)))

(defvar agent-shell-antigravity-acp-command)
(with-eval-after-load 'agent-shell-antigravity
  (setq agent-shell-antigravity-acp-command '("/usr/local/bin/jetski" "acp")))

(provide 'dpc-sys-darwin)

;;; dpc-sys-darwin.el ends here
