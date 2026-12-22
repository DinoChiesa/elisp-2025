;;; dpc-sys-windows-nt.el --- functions for windows, for Dino.  -*- lexical-binding: t; -*-
;;
;; Author: Dino Chiesa
;; Created: Saturday,  8 March 2025, 19:52
;; Version: 2025.03.08
;; Keywords: utility
;; License: New BSD

;;; Commentary:
;;
;; Windows-specific Emacs configuration:
;; - 8.3 short-path resolution and Git-bundled grep/find/xargs setup.
;; - UTF-16LE clipboard coding, PowerShell (`pwsh.exe') shell, and Python UTF-8 env.
;; - GUI font, symbol, emoji, and initial frame sizing.
;; - `package-gnupghome-dir' MSYS/WSL path fixup for GnuPG.

;;; Code:

(require 'seq)
(require 'subr-x)

(defvar archive-zip-use-pkzip)
(defvar archive-zip-extract)
(defvar explicit-shell-file-name)
(defvar explicit-pwsh.exe-args)
(declare-function grep-apply-setting "grep" (symbol value))

(defun dpc-windows-nt-shortpath (s)
  "Resolves paths containing spaces (like paths starting from \"c:\\program files\")
into the short-path form on windows. This makes it easier for emacs to execute
commands in such directories."
  (when s
    (let ((escaped (replace-regexp-in-string "'" "''" s t t)))
      (with-temp-buffer
        (when (zerop (call-process "pwsh.exe" nil t nil
                                   "-NoProfile" "-Command"
                                   (format "(New-Object -ComObject Scripting.FileSystemObject).GetFolder('%s').ShortPath"
                                           escaped)))
          (string-trim (buffer-string)))))))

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
  (let* ((case-fold-search t)
         (git-cmd (executable-find "git"))
         (git-bin-dir (and git-cmd
                           (dpc-windows-nt-shortpath
                            (replace-regexp-in-string "cmd/git\\.exe" "usr/bin" git-cmd t t)))))
    (if (and git-bin-dir (file-exists-p git-bin-dir))
        (let ((rfn1 (lambda (s) (replace-regexp-in-string "PATH" git-bin-dir s t t)))
              ;; I don't know why forward slashes don't work for the grep exes, but they don't.
              (rfn2 (lambda (s) (replace-regexp-in-string "/" "\\" s t t))))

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

(setq temporary-file-directory "c:/tmp")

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

(when (display-graphic-p)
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
    (set-fontset-font t 'emoji (font-spec :family "Segoe UI Emoji") nil 'prepend)))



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
         (replace-regexp-in-string
          "\\`\\([A-Za-z]\\):/"
          (lambda (m) (format "/%s/" (downcase (match-string 1 m))))
          (replace-regexp-in-string "\\\\" "/" (or (getenv "HOME") "") t t)
          t)
         "/.emacs.d/elpa/gnupg"))


(defvar dired-mode-map)
(declare-function dired-w32-browser "w32-browser")

(with-eval-after-load 'dired
  (when (require 'w32-browser nil 'noerror)
    (define-key dired-mode-map (kbd "W") #'dired-w32-browser)))

;; Windows support for MELPA `fzf' (https://github.com/bling/fzf.el).
;; Mainstream fzf.el relies on `term.el' (Unix PTYs), which does not work on
;; native Windows Emacs.  This advice adapts the external cmd.exe + temp-file
;; approach from John Ciolfi's fork (https://github.com/JohnC32/fzf.el,
;; commits 1075a26 and 847b72e), submitted as PR #112 on bling/fzf.el
;; (https://github.com/bling/fzf.el/pull/112, addressing Issue #110).
(defvar fzf/executable)
(declare-function fzf-with-command "fzf" (command action &optional directory))

(defvar dpc-fzf--windows-result-files nil
  "Cons of (RESULT-FILE . BAT-FILE) for the active Windows fzf invocation.")
(defvar dpc-fzf--windows-directory-and-action nil
  "Cons of (DIRECTORY . ACTION) for the active Windows fzf invocation.")
(defvar dpc-fzf--windows-tmp-entries-file nil
  "Temporary entries file used by `fzf-with-entries' on Windows.")

(defun dpc-fzf--windows-cmd-sentinel (_proc msg)
  "Clean up temp files and invoke the fzf action when cmd.exe finishes.
MSG is the process status change string from `set-process-sentinel'."
  (let ((result-file (car dpc-fzf--windows-result-files))
        (bat-file (cdr dpc-fzf--windows-result-files))
        (entries-file dpc-fzf--windows-tmp-entries-file)
        target)
    (when (and result-file
               (file-exists-p result-file)
               (string-match-p "finished" msg))
      (with-temp-buffer
        (insert-file-contents-literally result-file)
        (setq target (replace-regexp-in-string "[\n\r]+\\'" "" (buffer-string)))))
    (dolist (tmp-file (list result-file bat-file entries-file))
      (when (and tmp-file (file-exists-p tmp-file))
        (delete-file tmp-file)))
    (setq dpc-fzf--windows-result-files nil
          dpc-fzf--windows-tmp-entries-file nil)
    (when (and target (not (string-empty-p target)))
      (let* ((directory (car dpc-fzf--windows-directory-and-action))
             (action (cdr dpc-fzf--windows-directory-and-action))
             (default-directory (or directory default-directory)))
        (funcall action target)))))

(defun dpc-fzf--start-windows (directory action)
  "Launch `fzf/executable' in an external cmd.exe window for DIRECTORY and ACTION."
  (unless (executable-find fzf/executable)
    (user-error "Can't find fzf/executable '%s'. Is it in your OS PATH?"
                fzf/executable))
  (let* ((result-file (make-temp-file "fzf_" nil ".txt"))
         (bat-file (replace-regexp-in-string
                    "/" "\\\\" (make-temp-file "fzf_" nil ".bat")))
         (default-directory (or directory default-directory)))
    (setq dpc-fzf--windows-result-files (cons result-file bat-file)
          dpc-fzf--windows-directory-and-action (cons directory action))
    (with-temp-file bat-file
      (insert "@echo off\n"
              "title FZF for Emacs\n"
              (shell-quote-argument fzf/executable) " "
              (if directory (concat "--header=\"[" directory "]\" ") "")
              ">\"" result-file "\"\n"))
    (let ((proc (start-process "cmd" nil "cmd.exe"
                               "/c" "start/wait" "cmd.exe" "/c" bat-file)))
      (set-process-sentinel proc #'dpc-fzf--windows-cmd-sentinel)
      (set-process-query-on-exit-flag proc nil))))

(defun dpc-fzf--around-start (_orig-fn directory action &optional _custom-args)
  "Replace `fzf--start' with `dpc-fzf--start-windows' on Windows."
  (dpc-fzf--start-windows directory action))

(defun dpc-fzf--around-with-entries (_orig-fn entries action &optional directory _validator)
  "Replace `fzf-with-entries' with a temp-file `cmd /c type' pipeline on Windows."
  (unless entries
    (user-error "No input entries specified"))
  (setq dpc-fzf--windows-tmp-entries-file
        (replace-regexp-in-string "/" "\\\\"
                                  (make-temp-file "fzf_entries_" nil ".txt")))
  (with-temp-file dpc-fzf--windows-tmp-entries-file
    (insert (mapconcat #'identity entries "\n")))
  (fzf-with-command
   (concat "cmd /c type \"" dpc-fzf--windows-tmp-entries-file "\"")
   action directory))

(with-eval-after-load 'fzf
  (advice-add 'fzf--start :around #'dpc-fzf--around-start)
  (advice-add 'fzf-with-entries :around #'dpc-fzf--around-with-entries))

(provide 'dpc-sys-windows-nt)

;;; dpc-sys-windows-nt.el ends here
