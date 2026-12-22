;;; dino-netrc.el --- fixed netrc parsing.  -*- lexical-binding: t; -*-

;; Copyright (C) 1989-1996, 1998, 2000-2013 Free Software Foundation,
;; Inc.

;; Derived from ange-ftp.el
;;
;; The netrc.el module provided with emacs does not handle netrc files
;; that use newlines as separators within records. This module fixes that.
;; It's SO SIMPLE!
;;
;; To use:
;; within a program call:
;;
;;   (dino-netrc-find "api.fiddlesticks.com")
;;
;; ...to get a list of (machine username password) for the
;; api.fiddlesticks.com host.
;;

;;; Code:

(defgroup dino-netrc nil
  "Simple netrc parsing helpers."
  :group 'convenience)

(defcustom dino-netrc-file "~/.netrc"
  "Path to the netrc file parsed by `dino-netrc-parse'."
  :type 'file
  :group 'dino-netrc)

(defun dino-netrc-parse-token (token limit)
  "Find TOKEN before LIMIT in the current buffer and return its value, or nil."
  (save-excursion
    (let ((re (concat "\\(?:^\\|[ \t\r\n,]\\)\\(" (regexp-quote token) "\\)\\(?:[ \t\r\n,]\\|$\\)")))
      (when (re-search-forward re limit t)
        (goto-char (match-end 1))
        (skip-chars-forward ", \t\r\n" limit)
        (when (< (point) limit)
          (if (eq (following-char) ?\") ; quoted token value
              (progn
                (forward-char 1)
                (let ((beg (point)))
                  (skip-chars-forward "^\"" limit)
                  (buffer-substring-no-properties beg (point))))
            (let ((beg (point)))
              (skip-chars-forward "^, \t\r\n" limit)
              (buffer-substring-no-properties beg (point)))))))))

(defun dino-netrc-parse-group ()
  "Parse one machine/default group at point and advance past it.
Returns (MACHINE LOGIN PASSWORD) or nil if incomplete."
  (let ((end (save-excursion
               (if (looking-at "machine\\(?:[ \t\r\n]\\|$\\)")
                   ;; Skip `machine' and the machine name that follows.
                   (progn
                     (skip-chars-forward "^ \t\r\n")
                     (skip-chars-forward " \t\r\n")
                     (skip-chars-forward "^ \t\r\n"))
                 ;; Skip `default'.
                 (skip-chars-forward "^ \t\r\n"))
               ;; Find start of the next `machine' or `default'
               ;; or the end of the buffer.
               (if (re-search-forward
                    "\\(?:^\\|[ \t\r\n]\\)\\(machine\\|default\\)\\(?:[ \t\r\n]\\|$\\)"
                    nil t)
                   (match-beginning 1)
                 (point-max))))
        machine login password)
    (setq machine  (dino-netrc-parse-token "machine"  end)
          login    (dino-netrc-parse-token "login"    end)
          password (dino-netrc-parse-token "password" end))
    (goto-char end)
    (and
     machine login
     (list machine login password))))


;; (defun dino-netrc-is-remote-host ()
;;   "return a list of (REMOTE-HOST SSH-PREFIX) if the `buffer-file-name'
;; represents a remote (ssh) file.  the SSH-PREFIX will be of the form
;; \"/ssh:remote-host:\"  Else return nil. "
;;   (let ((remote-host
;;          (save-match-data ; is usually a good idea
;;            (and
;;             (string-match "^/ssh:\\([^:]+\\):" dir)
;;             (match-string 1 dir)
;;             ))))
;;     (and remote-host
;;          (list remote-host
;;                (concat "/ssh:" remote-host ":")  ))))


(defun dino-netrc-parse ()
  "Parse `dino-netrc-file' into a list of (MACHINE LOGIN PASSWORD) entries."
  (let ((file (expand-file-name dino-netrc-file))
        (default-directory "~/")
        (element nil)
        (parse-alist nil))
    (unless (file-readable-p file)
      (user-error "Netrc file not readable: %s" file))
    (with-temp-buffer
      (insert-file-contents file)
      ;; (setq buffer-file-name file)
      ;; (setq default-directory (file-name-directory file))
      ;; (normal-mode t)
      ;; (run-hooks 'find-file-hook)
      (goto-char (point-min))
      (while (search-forward-regexp "^[ \t]*#.*$" nil t)
        (replace-match ""))
      (goto-char (point-min))
      (skip-chars-forward " \t\r\n")
      (while (not (eobp))
        (and (setq element (dino-netrc-parse-group))
             (push element parse-alist))))
    (nreverse parse-alist)))

(defun dino-netrc-basic-auth-header (username &optional password)
  "Produce an HTTP Basic Auth header value for USERNAME and PASSWORD.
Optionally, pass a list of (USERNAME PASSWORD) as the first argument,
or pass a machine-name string as the only argument to look up the pair
in `dino-netrc-file'.

A typical use might be:
  (dino-netrc-basic-auth-header (cdr (dino-netrc-find machine-name)))

or
  (dino-netrc-basic-auth-header machine-name)"
  (unless password
    (if (listp username)
        (setq password (cadr username)
              username (car username))
      (let ((result (cdr (dino-netrc-find username))))
        (unless result
          (user-error "No .netrc entry found for %s" username))
        (setq username (car result)
              password (cadr result)))))
  (concat "Basic "
          (base64-encode-string
           (encode-coding-string (concat username ":" (or password "")) 'utf-8)
           t)))

(defun dino-netrc-basic-auth-creds (machine-name)
  "Retrieve a (USERNAME PASSWORD) list from .netrc for MACHINE-NAME.

A typical use might be:
  (dino-netrc-basic-auth-creds \"api.enterprise.apigee.com\")
"
  (cdr (dino-netrc-find machine-name)))


(defun dino-netrc-find (machine)
  "Parse .netrc for MACHINE and return a list of (MACHINE LOGIN PASSWORD)."
  (let ((tuples (dino-netrc-parse)))
    (assoc machine tuples)))

(provide 'dino-netrc)

;;; dino-netrc.el ends here
