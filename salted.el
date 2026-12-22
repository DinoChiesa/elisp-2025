;;; salted.el  -*- coding: utf-8; lexical-binding: t;  -*-

;; Functions for opening files encrypted with "salt_file"
;;
;; Copyright (c) 2019-2025 Google LLC
;;
;; Author: Dino Chiesa
;; Version: 20250517
;; Created: Monday, 28 October 2019, 16:15
;; Url: https://github.com/DinoChiesa/salted
;;

;;; Commentary:
;;
;; Pretty simple: if you open a file with a name that ends in .salted , this
;; code will ask you for a passphrase and will decrypt the file. Subsequent
;; saves will re-encrypt the file.
;;
;; To use it, go get the salt_file utility from
;; https://github.com/DinoChiesa/salted. Then put the following in your
;; ~/.emacs:
;;
;;     (require 'salted)
;;     (setq salted--salt-file-utility "~/location/of/salt_file")
;;     (add-to-list 'auto-mode-alist '("\\.salted\\'" . salted-file-mode))
;;
;; or:
;;    (use-package salted
;;      :defer t
;;      :commands (salted-save-buffer-to-new-encrypted-file salted-file-mode)
;;      :config
;;      (setq salted--salt-file-utility
;;            (executable-find
;;             (if (eq system-type 'windows-nt)
;;                 "salt_file.exe"
;;               "salt_file")))
;;      (add-to-list 'auto-mode-alist '("\\.salted\\'" . salted-file-mode)))
;;

;; Then just use emacs as normal, to open a file with a .salted extension.
;;
;; To encrypt a file, open a plain text file, then
;;    M-x salted-save-buffer-to-new-encrypted-file
;;
;; NB: If you have "untabify" set in a before-save-hook, you need to remove or
;; disable it for buffers with .salted files; untabifying in the
;; before-save-hook can modify the ciphertext byte stream, which makes it
;; un-decryptable.
;;

;;; Code:

(require 'simple)
(require 'subr-x)

(defvar salted--salt-file-utility
  (if (eq system-type 'windows-nt)
      "~/bin/salt_file.exe"
    "~/bin/salt_file")
  "The location of the salt_file utility to encrypt and decrypt.")

(defvar-local salted--salt-file-passphrase ""
  "The passphrase for the current salted buffer.")

;; (defun salted-decrypt-file (passwd)
;;   "decrypt the file"
;;   (let ((coding-system-for-write 'no-conversion)
;;         (coding-system-for-read 'no-conversion))
;;     (call-process-region (point-min) (point-max) salted--salt-file-utility
;;                          t t nil "-in" buffer-file-name "-out" "-" "-passphrase" passwd "-decrypt")))

(defun salted--utility-path ()
  "Return the expanded path to `salted--salt-file-utility' if executable."
  (let ((path (and (stringp salted--salt-file-utility)
                   (not (string-empty-p salted--salt-file-utility))
                   (expand-file-name salted--salt-file-utility))))
    (unless (and path (file-executable-p path))
      (user-error "salt_file utility not found or not executable: %s"
                  salted--salt-file-utility))
    path))

(defun salted--run (passphrase mode output-target &rest args)
  "Run `salted--salt-file-utility' on the current buffer with ARGS.
Passes PASSPHRASE via the SALT_FILE_PASSPHRASE environment variable.
MODE is either `encrypt' or `decrypt', controlling coding systems.
OUTPUT-TARGET is `replace' to replace the current buffer with stdout,
or a file path string to write stdout to that file, only if the utility
exits with status 0."
  (let* ((utility (salted--utility-path))
         (source-buf (current-buffer))
         (decrypt-p (eq mode 'decrypt))
         (coding-system-for-write (if decrypt-p 'no-conversion 'utf-8))
         (coding-system-for-read (if decrypt-p 'utf-8 'no-conversion))
         (process-environment
          (cons (concat "SALT_FILE_PASSPHRASE=" passphrase)
                process-environment))
         (err-file (make-temp-file "salted-err-")))
    (unwind-protect
        (with-temp-buffer
          (set-buffer-multibyte decrypt-p)
          (let* ((out-buf (current-buffer))
                 (exit-code
                  (with-current-buffer source-buf
                    (apply #'call-process-region
                           (point-min) (point-max)
                           utility
                           nil (list out-buf err-file) nil
                           args))))
            (unless (zerop exit-code)
              (let ((err-msg (with-temp-buffer
                               (insert-file-contents err-file)
                               (string-trim (buffer-string)))))
                (when (string-empty-p err-msg)
                  (setq err-msg (string-trim (buffer-string))))
                (error "salt_file failed (exit %d): %s" exit-code err-msg)))
            (cond
             ((eq output-target 'replace)
              (with-current-buffer source-buf
                (erase-buffer)
                (set-buffer-multibyte decrypt-p)
                (insert-buffer-substring out-buf)))
             ((stringp output-target)
              (let ((coding-system-for-write 'no-conversion))
                (write-region (point-min) (point-max) output-target nil 'silent))))))
      (when (file-exists-p err-file)
        (delete-file err-file)))))

(defun salted-decrypt-buffer (&optional passphrase)
  "Decrypt the current buffer in place using PASSPHRASE."
  (interactive)
  (unless (stringp passphrase)
    (setq passphrase (read-passwd "passphrase: ")))
  (salted--run passphrase 'decrypt 'replace "-in" "-" "-out" "-" "-decrypt"))

(defun salted-encrypt-buffer-to-file (&optional passphrase)
  "Encrypt the current buffer in place using PASSPHRASE."
  (interactive)
  (unless (stringp passphrase)
    (setq passphrase (read-passwd "passphrase: ")))
  (message "encrypting (%s)" (or buffer-file-name (buffer-name)))
  (salted--run passphrase 'encrypt 'replace "-in" "-" "-out" "-"))

(defun salted-save-buffer-to-new-encrypted-file (&optional passphrase)
  "Save the current buffer in encrypted form to a new .salted file."
  (interactive)
  (let ((file-path (buffer-file-name)))
    (if file-path
        (let ((out-file-path (concat file-path ".salted")))
          (unless (stringp passphrase)
            (setq passphrase (read-passwd "passphrase: ")))
          (message "encrypting to (%s)" out-file-path)
          (salted--run passphrase 'encrypt out-file-path "-in" "-" "-out" "-"))
      (message "buffer is not visiting a file - cannot encrypt"))))

(defun salted--write-contents ()
  "Encrypt the current buffer and write ciphertext to `buffer-file-name'.
Intended for buffer-local `write-contents-functions' so the live buffer
and its undo history remain plaintext."
  (message "encrypting to (%s)" buffer-file-name)
  (salted--run salted--salt-file-passphrase 'encrypt buffer-file-name
               "-in" "-" "-out" "-")
  (set-buffer-modified-p nil)
  (set-visited-file-modtime)
  t)

(define-generic-mode 'salted-file-mode
  (list ?#)
  nil nil
  '("\\.salted\\'")
  (list (lambda ()
          (auto-save-mode -1)
          (setq-local backup-inhibited t)
          (setq-local salted--salt-file-passphrase (read-passwd "passphrase: "))
          (unless (zerop (buffer-size))
            (salted-decrypt-buffer salted--salt-file-passphrase))
          (goto-char (point-min))
          (set-buffer-modified-p nil)
          (add-hook 'write-contents-functions #'salted--write-contents nil t)
          (add-hook 'kill-buffer-hook
                    (lambda ()
                      (setq salted--salt-file-passphrase nil))
                    nil t)))
  "Mode for salted encrypted files")

(provide 'salted)

;;; salted.el ends here
