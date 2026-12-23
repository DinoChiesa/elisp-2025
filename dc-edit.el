;;; dc-edit.el --- editing and buffer utilities for Dino   -*- coding: utf-8; lexical-binding: t;  -*-

;; Author: Dino Chiesa
;; Version: 2026.10.24
;; Keywords: utility, editing
;; License: New BSD

;;; Commentary:
;;
;; General text, code, buffer, and editing utilities:
;; - Filename insertion and in-place replacement (`dc-edit/insert-filename',
;;   `dc-edit/replace-filename', `dc-edit/replace-filename-no-extension').
;; - Linefeed normalization, indentation, untabify, and buffer revert.
;; - Base64 file encoding, UUID generation/replacement, URL encode/decode,
;;   and rectangular column summing.
;; - Paired-quote / bracket typeover helpers.
;; - Word casing (`camelCase' <-> `snake_case') and word/line sorting.
;; - External buffer formatters (`shfmt', `nclfmt', `gclfmt').
;; - Random string generation, enriched-text view toggle, and comment-header
;;   metadata extraction.
;;

;;; Code:

(require 'cl-lib)
(require 'pulse)
(require 'subr-x)
(require 'sort)
(require 'url-util)

(defvar enriched-mode)

;;; Filename insertion and replacement

(defconst dc-edit--short-filename-regex "[A-Za-z][-A-Za-z0-9_.]*\\.[-A-Za-z0-9_]+"
  "Regexp for finding a filename.")

(defconst dc-edit--short-filename-no-extension-regex "[A-Za-z][-A-Za-z0-9_]*"
  "Regexp for finding a filename without an extension.")

(defun dc-edit/fixup-linefeeds ()
  "Replace DOS CR-LF (\\xd\\xa) with Unix LF (\\xa)."
  (interactive)
  (save-excursion
    (goto-char (point-min))
    (while (search-forward "\xd" nil t)
      (replace-match "" nil t))))

(defun dc-edit/sort-lines-nocase ()
  "Sort lines in region case-insensitively."
  (interactive)
  (let ((sort-fold-case t))
    (call-interactively 'sort-lines)))

(defun dc-edit/insert-filename (&optional arg)
  "Insert the name of the file behind the buffer at point.
When invoked with prefix ARG (C-u), sets the full directory path into
the kill ring instead of inserting. Also works in Dired buffers."
  (interactive "P")
  (let* ((full-path
          (or (buffer-file-name)
              (and (derived-mode-p 'dired-mode)
                   (or (and (fboundp 'dired-current-directory)
                            (dired-current-directory))
                       default-directory))))
         (fname
          (when full-path
            (if arg
                full-path
              (file-name-nondirectory (directory-file-name full-path))))))
    (if (not fname)
        (message "No file or directory associated with buffer")
      (kill-new fname)
      (if (and (not arg)
               (not buffer-read-only))
          (insert fname)
        (message "%s" fname)))))

(defun dc-edit--maybe-delete-filename-under-point (no-extension)
  "Delete a filename spanning point on the current line and return it.
When NO-EXTENSION is non-nil, match a filename without an extension.
Moves point to the start of the deleted match, or leaves point
unchanged and returns nil if no match spans point."
  (let ((orig-point (point))
        (line-beg (line-beginning-position))
        (line-end (line-end-position))
        (regex (if no-extension
                   dc-edit--short-filename-no-extension-regex
                 dc-edit--short-filename-regex))
        (found nil))
    (save-excursion
      (save-match-data
        (goto-char line-beg)
        (while (and (not found) (re-search-forward regex line-end t))
          (let ((beg (match-beginning 0))
                (end (match-end 0)))
            (when (<= beg orig-point end)
              (setq found (list beg end (buffer-substring-no-properties beg end))))))))
    (when found
      (delete-region (nth 0 found) (nth 1 found))
      (goto-char (nth 0 found))
      (nth 2 found))))

(defun dc-edit/replace-filename (&optional arg)
  "Replace the filename at point with the buffer's filename.
With prefix ARG, insert the base filename without its extension."
  (interactive "P")
  (if-let* ((buf-file (buffer-file-name)))
      (let* ((no-extension arg)
             (full-fname (file-name-nondirectory buf-file))
             (fname (if no-extension
                        (file-name-sans-extension full-fname)
                      full-fname)))
        (kill-new fname)
        (dc-edit--maybe-delete-filename-under-point no-extension)
        (insert fname))
    (message "Buffer is not visiting a file")))

(defun dc-edit/replace-filename-no-extension ()
  "Insert the base name of the file behind the buffer at point, replacing existing."
  (interactive)
  (dc-edit/replace-filename t))

;;; Indentation & Untabify

(defun dc-edit/indent-buffer ()
  "Re-indent an entire buffer."
  (interactive)
  (indent-region (point-min) (point-max)))

(defun dc-edit/toggle-buffer-modified ()
  "Toggle the `buffer-modified-p' value for the current buffer."
  (interactive)
  (set-buffer-modified-p (not (buffer-modified-p))))

(defvar dc-edit-no-untabify-modes '(makefile-mode BSDmakefile salted-file-mode)
  "List of modes for which untabify is not desired on save.")

(defun dc-edit/untabify-maybe ()
  "Untabify current buffer unless major-mode is in `dc-edit-no-untabify-modes'."
  (interactive)
  (when (and (not indent-tabs-mode)
             (or (not dc-edit-no-untabify-modes)
                 (cl-every (lambda (m) (not (derived-mode-p m)))
                           dc-edit-no-untabify-modes)))
    (untabify (point-min) (point-max))))

(defun dc-edit/untabify-unconditionally ()
  "Untabify the current buffer completely and unconditionally."
  (interactive)
  (untabify (point-min) (point-max)))

(defun dc-edit/revert-buffer-unconditionally ()
  "Revert the current buffer unconditionally."
  (interactive)
  (revert-buffer t t))

;;; Base64

(defun dc-edit/base64-encode-file (filename)
  "Return base64 encoding of FILENAME."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally filename)
    (base64-encode-region (point-min) (point-max))
    (buffer-string)))

(defun dc-edit/base64-insert-file (filename)
  "Insert the base64 encoding of FILENAME at point."
  (interactive "*fFile? ")
  (let ((beg (point))
        (b64 (dc-edit/base64-encode-file filename)))
    (kill-new b64)
    (insert b64)
    (push-mark beg t t)))

;;; UUIDs

(defconst dc-edit-uuid-regex "[a-fA-F0-9]\\{8\\}-[a-fA-F0-9]\\{4\\}-[a-fA-F0-9]\\{4\\}-[a-fA-F0-9]\\{4\\}-[a-fA-F0-9]\\{12\\}"
  "Regexp for UUID.")

(defun dc-edit--maybe-delete-uuid-under-point ()
  "Delete a UUID spanning point on the current line and return t.
Moves point to the start of the deleted UUID, or leaves point
unchanged and returns nil if no UUID spans point."
  (let ((orig-point (point))
        (line-beg (line-beginning-position))
        (line-end (line-end-position))
        (found nil))
    (save-excursion
      (save-match-data
        (goto-char line-beg)
        (while (and (not found) (re-search-forward dc-edit-uuid-regex line-end t))
          (let ((beg (match-beginning 0))
                (end (match-end 0)))
            (when (<= beg orig-point end)
              (setq found (cons beg end)))))))
    (when found
      (delete-region (car found) (cdr found))
      (goto-char (car found))
      t)))

(defvar dc-edit-uuidgen-prog
  (if (eq system-type 'windows-nt)
      "pwsh.exe -command \"& {[guid]::NewGuid().ToString()}\""
    "/usr/bin/uuidgen")
  "Program to generate one UUID and emit it to stdout.")

(defun dc-edit/uuid-gen ()
  "Generate a new UUID string and return it."
  (string-trim (shell-command-to-string dc-edit-uuidgen-prog)))

(defun dc-edit/insert-uuid ()
  "Insert a new UUID at point, replacing any existing UUID under point."
  (interactive)
  (let ((uuid (dc-edit/uuid-gen)))
    (kill-new uuid)
    (dc-edit--maybe-delete-uuid-under-point)
    (insert uuid)))

;; removed , not used?   2026-12-19
;; (defun dc-edit/csharp-snippet ()
;;   "Narrow to enclosing curly brace block."
;;   (interactive)
;;   (save-excursion
;;     (re-search-backward "{")
;;     (forward-char 1)
;;     (set-mark (point))
;;     (re-search-forward "}")
;;     (forward-char -1)
;;     (narrow-to-region (point) (mark))))

(defun dc-edit/file-contents-as-string (filename)
  "Get the contents of FILENAME as a string."
  (with-temp-buffer
    (insert-file-contents filename)
    (buffer-substring-no-properties (point-min) (point-max))))

;; removed , not used?   2026-12-19
;; (defun dc-edit/log (label text &rest args)
;;   "Log message control string TEXT with ARGS prefixed by LABEL."
;;   (let ((msg (apply #'format text args)))
;;     (message "%s %s %s" label (format-time-string "%H:%M:%S") msg)))

(defun dc-edit/urlencode-region (start end)
  "URL-encode the string in region from START to END."
  (interactive "r")
  (save-excursion
    (let ((encoded (url-hexify-string (buffer-substring-no-properties start end))))
      (delete-region start end)
      (goto-char start)
      (insert encoded))))

(defun dc-edit/urldecode-region (start end)
  "URL-decode the string in region from START to END."
  (interactive "r")
  (save-excursion
    (let ((decoded (url-unhex-string (buffer-substring-no-properties start end))))
      (delete-region start end)
      (goto-char start)
      (insert decoded))))

(defun dc-edit/sum-column (start end)
  "Sum a column of numbers in rectangular region between START and END."
  (interactive "r")
  (let ((lines (extract-rectangle start end))
        (sum 0))
    (with-temp-buffer
      (insert (string-join lines "\n"))
      (goto-char (point-min))
      (while (re-search-forward "-?[0-9]*\\.?[0-9]+" nil t)
        (setq sum (+ sum (string-to-number (match-string 0))))))
    (kill-new (format "%f" sum))
    (message "Sum: %f" sum)))

;; removed , not used?   2026-12-19
;; (defun dc-edit/insert-as-self (char n)
;;   "Insert CHAR N times simulating `self-insert-command'."
;;   (let ((last-command-event char)
;;         (repeat (or n 1)))
;;     (self-insert-command repeat)))

(defun dc-edit/insert-paired-quotes (arg)
  "Skip over a matching closing quote, or insert ARG paired quotes."
  (interactive "*p")
  (let ((char last-command-event))
    (if (and (or (eq char ?\") (eq char ?\'))
             (eq char (following-char)))
        (forward-char)
      (self-insert-command arg)
      (self-insert-command arg)
      (forward-char (- arg)))))

(defvar dc-edit-skeleton-pair-alist
  '((?\) . ?\()
    (?\> . ?\<)
    (?\] . ?\[)
    (?\" . ?\"))
  "Alist of close/open brackets for typeover handling.")

(defun dc-edit/skeleton-pair-end (arg)
  "Skip over a matching closing bracket, or insert it ARG times."
  (interactive "*p")
  (let ((char last-command-event))
    (if (and (assq char dc-edit-skeleton-pair-alist)
             (eq char (following-char)))
        (forward-char)
      (self-insert-command arg))))

;; removed , not used?   2026-12-19
;; (defun dc-edit/escape-braces-in-regex (str)
;;   "Replace { with \\{ and } with \\} in STR."
;;   (replace-regexp-in-string "\\(\u007b\\|\u007d\\)" "\\\\\\1" str nil nil))

;;; Casing & Word Sorting

(defun dc-edit/camel-to-snakecase-word-at-point ()
  "Convert camelCase to snake_case for the word at point."
  (interactive)
  (when-let* ((bounds (bounds-of-thing-at-point 'word)))
    (save-excursion
      (let ((start (car bounds))
            (end (copy-marker (cdr bounds)))
            (case-fold-search nil))
        (unwind-protect
            (progn
              (goto-char start)
              (while (re-search-forward "\\([A-Z]\\)" end t)
                (replace-match
                 (concat (if (> (match-beginning 0) start) "_" "")
                         (downcase (match-string 1)))
                 t t)))
          (set-marker end nil))))))

(defun dc-edit/snake-to-camelcase-word-at-point ()
  "Convert snake_case to camelCase for the word at point."
  (interactive)
  (when-let* ((bounds (bounds-of-thing-at-point 'symbol)))
    (save-excursion
      (let ((start (car bounds))
            (end (copy-marker (cdr bounds)))
            (case-fold-search nil))
        (unwind-protect
            (progn
              (goto-char start)
              (while (re-search-forward "_\\([a-z]\\)" end t)
                (replace-match (upcase (match-string 1)) t t)))
          (set-marker end nil))))))

(defun dc-edit/sort-words-in-region (begin end &optional case-insensitive)
  "Sort words in region between BEGIN and END.
With prefix argument CASE-INSENSITIVE (C-u), sort is case-insensitive."
  (interactive "r\nP")
  (let* ((region-string (buffer-substring-no-properties begin end))
         (words (split-string region-string "[[:space:]]+" t))
         (sorted-words (sort words
                             (if case-insensitive
                                 (lambda (a b) (string< (downcase a) (downcase b)))
                               #'string<)))
         (new-string (string-join sorted-words " ")))
    (delete-region begin end)
    (insert new-string)))

(defun dc-edit/indent-line-to-current-column ()
  "Indent the current line to point's column."
  (interactive)
  (indent-line-to (current-column)))

(defun dc-edit/copy-symbol-at-point ()
  "Copy the symbol at point to the kill ring with brief pulse feedback."
  (interactive)
  (if-let* ((bounds (bounds-of-thing-at-point 'symbol))
            (sym (buffer-substring-no-properties (car bounds) (cdr bounds))))
      (progn
        (kill-new sym)
        (pulse-momentary-highlight-region (car bounds) (cdr bounds))
        (message "Copied: %s" sym))
    (user-error "No symbol at point")))

;;; External Formatters

(defun dc-edit/shell-command-on-buffer (command)
  "Run COMMAND on entire buffer, replacing buffer contents."
  (save-excursion
    (let ((output-goes-to-current-buffer t)
          (output-replaces-current-content t))
      (shell-command-on-region (point-min)
                               (point-max)
                               command
                               output-goes-to-current-buffer
                               output-replaces-current-content))))

(defun dc-edit/shfmt-buffer ()
  "Run shfmt on current buffer."
  (interactive)
  (let ((shfmt-cmd (or (executable-find "shfmt")
                       (let ((fallback (expand-file-name "~/go/bin/shfmt")))
                         (and (file-exists-p fallback) fallback)))))
    (if shfmt-cmd
        (let ((args `("-ln"
                      ,(cl-case (bound-and-true-p sh-shell)
                         (sh "posix")
                         (bash "bash")
                         (t "bash"))
                      "-i"
                      ,(number-to-string (if (boundp 'sh-basic-offset) sh-basic-offset 4))
                      ,@(when-let* ((fname (buffer-file-name)))
                          (list "--filename" fname))
                      "-")))
          (apply #'dc-edit--format-buffer-with-command shfmt-cmd args))
      (message "Cannot find shfmt"))))

(defun dc-edit--format-buffer-with-command (program &rest args)
  "Filter the current buffer through PROGRAM with ARGS, replacing on exit 0."
  (let ((source-buf (current-buffer))
        (saved-point (point)))
    (with-temp-buffer
      (let* ((out-buf (current-buffer))
             (exit-code
              (with-current-buffer source-buf
                (apply #'call-process-region
                       (point-min) (point-max)
                       program nil out-buf nil args))))
        (if (zerop exit-code)
            (with-current-buffer source-buf
              (replace-region-contents (point-min) (point-max)
                                       (if (version< emacs-version "31.1")
                                           (lambda () out-buf)
                                         out-buf))
              (goto-char (min saved-point (point-max))))
          (error "%s failed (exit %d): %s"
                 (file-name-nondirectory program)
                 exit-code
                 (string-trim (buffer-string))))))))

(defun dc-edit/nclfmt-buffer ()
  "Run nclfmt on the current buffer."
  (interactive)
  (if-let* ((fname (buffer-file-name))
            (_ (or (string-suffix-p ".ncl" fname)
                   (string-suffix-p ".blueprint" fname))))
      (if-let* ((nclfmt-cmd (executable-find "nclfmt")))
          (dc-edit--format-buffer-with-command nclfmt-cmd "-")
        (message "Cannot find nclfmt"))
    (message "Not a .ncl or .blueprint file")))

(defun dc-edit/gclfmt-buffer ()
  "Run gclfmt on the current buffer."
  (interactive)
  (if-let* ((fname (buffer-file-name))
            (_ (string-suffix-p ".pp" fname)))
      (if-let* ((gclfmt-cmd (executable-find "gclfmt")))
          (dc-edit--format-buffer-with-command gclfmt-cmd "--input_filename" fname)
        (message "Cannot find gclfmt"))
    (message "Not a .pp file")))

;;; Miscellaneous

(defun dc-edit/generate-random-string (len)
  "Return a random string of length LEN."
  (let* ((chars "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-._~")
         (l (length chars))
         (res ""))
    (dotimes (_ len res)
      (setq res (concat res (char-to-string (elt chars (random l))))))))

(defun dc-edit/get-value-from-comments (marker-string line-limit)
  "Extract the string following \"MARKER-STRING:\" in the current buffer.
If LINE-LIMIT is positive, searches the first LINE-LIMIT lines.
If LINE-LIMIT is negative, searches the final |LINE-LIMIT| lines.
If LINE-LIMIT is 0, searches the entire buffer."
  (save-excursion
    (save-restriction
      (widen)
      (let (start search-limit)
        (cond ((> line-limit 0)
               (goto-char (setq start (point-min)))
               (forward-line line-limit)
               (setq search-limit (point)))
              ((< line-limit 0)
               (goto-char (setq search-limit (point-max)))
               (forward-line line-limit)
               (setq start (point)))
              (t
               (setq start (point-min))
               (setq search-limit (point-max))))
        (let ((re-string
               (concat "\\b" (regexp-quote marker-string) "[ \t]*:[ \t]*\\(.+\\)$")))
          (when (and start
                     (< (goto-char start) search-limit)
                     (re-search-forward re-string search-limit 'move))
            (buffer-substring-no-properties
             (match-beginning 1)
             (match-end 1))))))))

(defun dc-edit/toggle-enriched-view ()
  "Toggle between rendered enriched text and raw markup in the current buffer."
  (interactive)
  (cond
   ;; If enriched-mode is ON, we want to show raw markup
   (enriched-mode
    (format-encode-buffer 'text/enriched)
    (enriched-mode -1)
    (set-buffer-modified-p nil) ; Optional: prevent immediate save prompt
    (message "Showing raw markup"))
   ;; If enriched-mode is OFF, we want to render the markup
   (t
    (format-decode-buffer 'text/enriched)
    (enriched-mode 1)
    (message "Showing rendered view"))))

(provide 'dc-edit)

;;; dc-edit.el ends here
