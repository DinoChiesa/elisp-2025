;;; dpc-jsonnet-mode-fixups.el --- some changes for jsonnet-mode -*- coding: utf-8; lexical-binding: t; -*-
;;
;; Author: Dino Chiesa
;; Created: Wednesday,  1 January 2025, 02:49
;; Package-Requires: ((emacs "29.1") (jsonnet-mode "0.1"))
;; Version: 2024.12.31
;; Keywords: jsonnet
;; License: New BSD

;;; Commentary:

;; To use:
;;   (require 'dpc-jsonnet-mode-fixups)
;;

;; jsonnet-mode uses `call-process' to invoke the jsonnet program. This does not work
;; for .jsonnet files that are visited over TRAMP.
;; I filed a PR https://github.com/tminor/jsonnet-mode/pull/34
;; but who knows if it will be merged. In the meantime, this will work.

;;; Code:

(require 'cl-lib)
(require 'compile)
(require 'jsonnet-mode)

(defun dc-jn/eval-buffer ()
  "Run jsonnet with the path of the current file.
This also works for remote files accessed over TRAMP."
  (interactive)
  (unless (buffer-file-name)
    (user-error "Buffer is not visiting a file"))
  (let ((file-to-eval (file-truename (buffer-file-name)))
        (search-dirs jsonnet-library-search-directories)
        (output-buffer-name "*jsonnet output*"))
    (save-some-buffers (not compilation-ask-about-save)
                       (let ((directories (cons (file-name-directory file-to-eval)
                                                search-dirs)))
                         (lambda ()
                           (when-let* ((bf (buffer-file-name)))
                             (member (file-name-directory (file-truename bf))
                                     directories)))))
    (let ((cmd jsonnet-command)
          (args (append jsonnet-command-options
                        (cl-loop for dir in search-dirs
                                 collect "-J"
                                 collect dir)
                        (list (file-local-name file-to-eval))))
          (dir-to-use-for-process-file (file-name-directory (buffer-file-name))))
      (with-current-buffer (get-buffer-create output-buffer-name)
        (setq buffer-read-only nil)
        (erase-buffer)
        (let ((default-directory dir-to-use-for-process-file))
          (if (zerop (apply #'process-file cmd nil t nil args))
              (progn
                (when (fboundp 'json-mode)
                  (json-mode))
                (view-mode))
            (compilation-mode nil)))
        (goto-char (point-min))
        (display-buffer (current-buffer) '(nil (inhibit-same-window . t)))))))

(define-key jsonnet-mode-map (kbd "C-c C-c") #'dc-jn/eval-buffer)


(defun dc-jn/lsp (&optional _interactive _project)
  "Compute the command to use for `jsonnet-language-server' with Eglot.
`eglot-server-programs' stores an alist of (MAJOR-MODE . CONTACT) pairs.
CONTACT can be a function accepting optional _INTERACTIVE and _PROJECT
arguments and returning a list of strings (PROGRAM [ARGS...]).

This function dynamically sets the jpath for `jsonnet-language-server'
based on `jsonnet-library-search-directories', which can be set in any
way, including via .dir-locals.el."
  (let ((search-dirs jsonnet-library-search-directories)
        (cmd "jsonnet-language-server"))
    (if search-dirs
        (cons cmd
              (cl-loop for dir in search-dirs
                       collect "-J"
                       collect dir))
      (list cmd))))

(provide 'dpc-jsonnet-mode-fixups)

;;; dpc-jsonnet-mode-fixups.el ends here
