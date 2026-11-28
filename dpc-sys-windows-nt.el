;;; dpc-sys-windows-nt.el --- functions for windows, for Dino.  -*- lexical-binding: t; -*-
;;
;; Author: Dino Chiesa
;; Created: Saturday,  8 March 2025, 19:52
;; Package-Requires: (package s)
;; URL:
;; X-URL:
;; Version: 2025.03.08
;; Keywords: utility
;; License: New BSD

;;; Commentary:

(require 's)

(defvar archive-zip-use-pkzip)
(defvar archive-zip-extract)
(defvar explicit-shell-file-name)
(defvar explicit-pwsh.exe-args)
(declare-function grep-apply-setting "grep" (symbol value))

(defun dpc-windows-nt-shortpath (s)
  "Resolves paths containing spaces (like paths starting from \"c:\\program files\")
into the short-path form on windows. This makes it easier for emacs to execute
commands in such directories."
  (and s (s-trim
          (shell-command-to-string
           (concat "pwsh.exe -Command (New-Object -ComObject Scripting.FileSystemObject).GetFolder('"
                   s
                   "').ShortPath")))))

(defun dpc-windows-nt-configure-external-utilities ()
  "Fixup some external utilities for use on Windows."
  (if (file-exists-p "C:/ProgramData/chocolatey/bin/dnzunzip.exe")
      (setq archive-zip-use-pkzip nil   ; i.e. use unzip instead
            archive-zip-extract '("C:/ProgramData/chocolatey/bin/dnzunzip.exe" "-")))

  (eval-after-load "grep"
    '(progn
       (dpc-windows-nt-fixup-grep-command))))


(defun dpc-windows-nt-fixup-grep-command ()
  "Fixup the grep command.

Git ships with unix-ish tools that actually work, so let's use the grep
there (and xargs, etc)."
  (require 'grep)
  (let* ((git-cmd (executable-find "git"))
         (git-bin-dir (and git-cmd
                           (dpc-windows-nt-shortpath
                            (replace-regexp-in-string "cmd/git\.exe" "usr/bin" git-cmd)))))
    (if (and git-bin-dir (file-exists-p git-bin-dir))
        (let ((rfn1 (lambda (s) (replace-regexp-in-string "PATH" (regexp-quote git-bin-dir) s)))
              ;; I don't know why forward slashes don't work for the grep exes, but they don't.
              (rfn2 (lambda (s) (replace-regexp-in-string "/" (regexp-quote "\\") s))))

          (progn
            (grep-apply-setting 'grep-use-null-device nil)
            (grep-apply-setting 'grep-command (funcall rfn2 (funcall rfn1 "PATH/grep.exe -H -i -n ")))

            ;; I don't know why there is both grep-find-command and grep-find-template
            (grep-apply-setting
             'grep-find-command
             (funcall rfn2
                      (funcall rfn1
                               "PATH/find.exe . -type f -print0 | PATH/xargs.exe -0 PATH/grep.exe -i -n ")))

            (grep-apply-setting
             'grep-find-template
             (funcall rfn2
                      (funcall rfn1
                               "PATH/find.exe <D> <X> -type f <F> -print0 | PATH/xargs.exe -0 PATH/grep.exe <C> -n --null -e <R>"))))))))

(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(ls-lisp-format-time-list (quote ("%Y-%m-%d %H:%M" "%Y-%m-%d %H:%M")))
 '(ls-lisp-use-localized-time-format t)
 '(temporary-file-directory (concat (getenv "HOME") "/AppData/Local/Temp")))

;; 20250405-1501
;;
;; The Windows API is built entirely on top of UTF-16.
;; This will not affect the coding system of the buffer, only of
;; handling of the clipboard. The shell is a different matter!
(when (eq system-type 'windows-nt)
  (set-next-selection-coding-system 'utf-16-le)
  (set-selection-coding-system 'utf-16-le)
  (set-clipboard-coding-system 'utf-16-le))

(setq explicit-shell-file-name "pwsh.exe") ;; for M-x shell. Do not use `shell-file-name'.
(setq explicit-pwsh.exe-args
      '("-NoExit" "-Command" "[Console]::OutputEncoding = [System.Text.Encoding]::UTF8"))

;; Set environment in case I use M-x shell, and then run a python terminal program.
(setenv "PYTHONUTF8" "1")
(setenv "PYTHONUNBUFFERED" "1") ;; for buffering output in pwsh.exe shells


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(dpc-windows-nt-configure-external-utilities)

(setq initial-frame-alist
      '((top . 80) (left . 400)
        (height . 54) (width . 212)))
(let ((preferred-fonts '("DejaVu Sans Mono" "Cascadia Mono" "Consolas")))
  (if-let* ((font (seq-find (lambda (f) (find-font (font-spec :name f))) preferred-fonts)))
      (progn
        (set-frame-font (concat font " 14") nil t)
        (unless (string= font "DejaVu Sans Mono")
          (message "dpc-sys-windows-nt: DejaVu Sans Mono not found; using %s. Consider installing DejaVu Sans Mono for full Unicode/SVG support." font)))
    (message "dpc-sys-windows-nt: None of %S found; using Emacs default font." preferred-fonts)))


;; sometimes agent-shell shows elisp ⧉. this allows it to resolve to the right glyph.
(when (find-font (font-spec :name "Segoe UI Symbol"))
  (set-fontset-font t 'symbol (font-spec :family "Segoe UI Symbol") nil 'append))


;; Emoji for rendering flags and etc. This is used in the time-zone package,
;; which includes country flags for the specific timezones. NB: Microsoft's
;; Segoe UI Emoji intentionally omits country flag glyphs - they will render as
;; two-letter country codes (US, GB) rather than colored flags. If you want
;; actual flag icons on Windows, install a font like Noto Color Emoji or Twemoji
;; and prepend that font family before Segoe UI Emoji to get flags.
(when (find-font (font-spec :name "Segoe UI Emoji"))
  (set-fontset-font t 'emoji (font-spec :family "Segoe UI Emoji") nil 'prepend))



;; 20251011-1123
;; On Windows
;; when using `install-package'
;; Failed to verify signature archive-contents.sig:
;; gpg: keyblock resource '/c/users/dpchi/c:/users/dpchi/.emacs.d/elpa/gnupg/pubring.kbx': No such file or directory
;;
;; Pay attention: that path is mangled.
;; https://www.reddit.com/r/emacs/comments/ymzw78/windows_elpa_gnupg_and_keys_problems/
;;
;; Setting package-gnupghome-dir to a "WSL" type form, seems to solve it.
;; eg "/c/users/dpchi/.emacs.d/elpa/gnupg/"
;;

;; 20260213-1422
;; When trying to decrypt with gpg in dired, I am getting a related error:
;; Error while decrypting with "c:/Program Files/Git/usr/bin/gpg.exe":
;;
;; gpg: keyblock resource '/c/Users/dpchi/.emacs.d/elpa/gnupg/c:\\users\\dpchi\\.gnupg/pubring.kbx': No such file or directory
;;
;; Running gpg from the command line also gives me odd results:
;;
;;   Home: /c/Users/dpchi/c:\users\dpchi\.gnupg
;;
;; Setting env var GNUPGHOME to "/c/Users/dpchi/.gnupg" seems to avoid THAT.
;; Not sure if it will avoid the other error.
;;
;; Separately, there was an update from Stephen Monnier to the
;; gnu-elpa-keyring-update package (v2025.10.1 from 2025-Oct-09).
;; There may have been a problem that was more general. In any case, my tests
;; subsequent to that, shows that I still need this, so for now it's staying.
;;

(setopt package-gnupghome-dir
        (concat
         (replace-regexp-in-string "c:/" "/c/"
                                   (replace-regexp-in-string "\\\\" "/" (getenv "HOME")))
         "/.emacs.d/elpa/gnupg"))


(provide 'dpc-sys-windows-nt)
