;;; restclient.el --- An interactive HTTP client for Emacs  -*- coding: utf-8; lexical-binding: t;  -*-
;;
;; Public domain.

;; Author: Pavel Kurnosov <pashky@gmail.com>
;; Maintainer: Dino Chiesa
;; Created: 01 Apr 2012
;; Keywords: http

;; Local fork maintained and extended by Dino Chiesa:
;; - variable references (`restclient-var') inside `:=' expressions
;; - `:-compact-json' request body compaction
;; - `text/event-stream' (SSE) payload handling
;; - `# rc-extract' response variable extraction
;; - zero external package dependencies (uses built-in `subr-x')

;; This file is not part of GNU Emacs.
;; This file is public domain software. Do what you want.

;;; Commentary:
;;
;; This is a tool to manually explore and test HTTP REST
;; webservices.  Runs queries from a plain-text query sheet, displays
;; results as a pretty-printed XML, JSON and even images.
;;
;; Open a buffer in `restclient-mode' (or start the file with
;; `# -*- restclient -*-') and press `C-c C-c' on any request block
;; (separated by `#` comment lines) to send it.
;;
;; Example 1 -- basic GET and POST requests:
;;
;;   # -*- restclient -*-
;;   # Simple GET request
;;   GET https://httpbin.org/get?foo=bar
;;
;;   # POST with a JSON body
;;   POST https://httpbin.org/post
;;   Content-Type: application/json
;;
;;   {
;;     "name": "emacs",
;;     "active": true
;;   }
;;
;; Example 2 -- variables, elisp expressions, and response extraction:
;;
;;   :host = https://httpbin.org
;;   :user = alice
;;   :pwd = s3cr3t
;;   :auth := (concat "Basic " (base64-encode-string (concat (restclient-var ":user") ":" (restclient-var ":pwd")) t))
;;   :-compact-json = true
;;
;;   # Send a request using variables and extract a field from the JSON
;;   # response into the kill ring (ready to yank as `:origin = ...'):
;;   POST :host/post
;;   Authorization: :auth
;;   Content-Type: application/json
;;
;;   {
;;     "greeting": "hello"
;;   }
;;   # rc-extract :origin = $(jq -r '.origin')

;;; Code:
;;
(require 'url)
(require 'json)
(require 'subr-x)
;;(require 'dash)

(defgroup restclient nil
  "An interactive HTTP client for Emacs."
  :group 'tools)

(defcustom restclient-log-request t
  "Log restclient requests to *Messages*."
  :group 'restclient
  :type 'boolean)

(defcustom restclient-same-buffer-response t
  "Re-use same buffer for responses or create a new one each time."
  :group 'restclient
  :type 'boolean)

(defcustom restclient-same-buffer-response-name "*HTTP Response*"
  "Name for response buffer."
  :group 'restclient
  :type 'string)

(defcustom restclient-inhibit-cookies nil
  "Inhibit restclient from sending cookies implicitly."
  :group 'restclient
  :type 'boolean)

(defvar restclient--within-call nil)

(defvar restclient--current-vars nil
  "Variable to hold the current alist of variables for `restclient--var0'.")

(defvar restclient--request-time-start nil)
(defvar restclient--request-time-end nil)

(defvar restclient-response-loaded-hook nil
  "Hook run after response buffer created and data loaded.")

(defvar restclient-http-do-hook nil
  "Hook to run before making request.")

;; The following disables the interactive request for user name and
;; password should an API call encounter a permission-denied response.
;; This API is meant to be usable without constant asking for username
;; and password.
(defun restclient--url-http-handle-authentication (orig-fn &rest args)
  "Suppress interactive auth prompts while `restclient--within-call' is non-nil."
  (if restclient--within-call
      t
    (apply orig-fn args)))
(advice-add 'url-http-handle-authentication :around #'restclient--url-http-handle-authentication)

(defun restclient--url-cache-extract (orig-fn &rest args)
  "Bypass the URL cache while `restclient--within-call' is non-nil."
  (unless restclient--within-call
    (apply orig-fn args)))
(advice-add 'url-cache-extract :around #'restclient--url-cache-extract)

(defun restclient--url-http-user-agent-string (orig-fn &rest args)
  "Omit the default User-Agent header while `restclient--within-call' is non-nil."
  (if restclient--within-call
      nil
    (apply orig-fn args)))
(advice-add 'url-http-user-agent-string :around #'restclient--url-http-user-agent-string)

(defun restclient--restore-header-variables ()
  "Reset `url-mime-*' header variables to their default values."
  (setq url-mime-charset-string (url-mime-charset-string))
  (setq url-mime-language-string nil)
  (setq url-mime-encoding-string nil)
  (setq url-mime-accept-string nil))

(defun restclient-http-do (method url headers entity &rest handle-args)
  "Send ENTITY and HEADERS to URL as a METHOD request.
Assumes interactive one-request-at-a-time use: timing, `url-mime-*', and
`restclient--within-call' are tracked in global variables and are not safe
for overlapping concurrent requests."
  (if restclient-log-request
      (message "HTTP %s %s Headers:[%s] Body:[%s]" method url headers entity))
  (let ((url-request-method method)
        (url (replace-regexp-in-string "#" "%23" (string-trim url)))
        (url-request-extra-headers '())
        (url-request-data (encode-coding-string entity 'utf-8)))
    (restclient--restore-header-variables)
    (dolist (header headers)
      (let* ((mapped (assoc-string (downcase (car header))
                                   '(("accept-encoding" . url-mime-encoding-string)
                                     ("accept-charset" . url-mime-charset-string)
                                     ("accept-language" . url-mime-language-string)
                                     ("accept" . url-mime-accept-string)))))
        (if mapped
            (set (cdr mapped) (cdr header))
          (setq url-request-extra-headers (cons header url-request-extra-headers)))
        ))
    (setq restclient--within-call t)
    (setq restclient--request-time-start (current-time))
    (run-hooks 'restclient-http-do-hook)
    (condition-case err
        (url-retrieve url 'restclient--http-handle-response
                      (append (list method url (if restclient-same-buffer-response
                                                   restclient-same-buffer-response-name
                                                 (format "*HTTP %s %s*" method url)))
                              handle-args)
                      nil restclient-inhibit-cookies)
      (error
       (setq restclient--within-call nil)
       (signal (car err) (cdr err))))))

(defvar restclient--content-type-regexp
  "^content-type:[ \t]+\\(\\w+\\)/\\(?:[^\\+\r\n]*\\+\\)*\\([^; \t\r\n]+\\)")

(defconst restclient--content-type-modes
  '(("text/xml" . xml-mode)
    ("application/xml" . xml-mode)
    ("application/json" . json-mode)
    ("application/x-yaml" . yaml-mode)
    ("image/png" . image-mode)
    ("image/jpeg" . image-mode)
    ("image/jpg" . image-mode)
    ("image/gif" . image-mode)
    ;; Dino - added for event-stream.
    ("text/event-stream" . text-mode)
    ("text/html" . html-mode))
  "Mapping from Content-Type media types to Emacs major modes.")

(defun restclient--strip-headers-and-guess-mode ()
  "Strip HTTP headers at point and return (MODE . HEADERS).
Determines MODE from the Content-Type header, falling back to XML or
JSON prefix checks, and finally `json-mode'."
  (let ((case-fold-search t)
        (start (point))
        (guessed-mode nil)
        (end-of-headers nil))
    (while (and (not (looking-at "^\\s-*$"))
                (eq (progn
                      (when (looking-at restclient--content-type-regexp)
                        (let ((media-type
                               (concat
                                (buffer-substring-no-properties (match-beginning 1) (match-end 1))
                                "/"
                                (buffer-substring-no-properties (match-beginning 2) (match-end 2)))))
                          (setq guessed-mode
                                (cdr (assoc-string media-type restclient--content-type-modes t)))))
                      (forward-line))
                    0)))
    (setq end-of-headers (point))
    (while (and (looking-at "^\\s-*$")
                (eq (forward-line) 0)))
    (unless guessed-mode
      (setq guessed-mode
            (or (assoc-default nil
                               ;; magic mode matches
                               '(("<\\?xml " . xml-mode)
                                 ("{\\s-*\"" . json-mode))
                               (lambda (re _dummy)
                                 (looking-at re)))
                'json-mode)))
    (let ((headers (buffer-substring-no-properties start end-of-headers)))
      (delete-region start (point))
      (cons guessed-mode headers))))

(defun restclient--unwrap-event-stream (mode)
  "Unwrap a single-event SSE payload when MODE is `text-mode'.
Returns `json-mode' if unwrapped, otherwise MODE unchanged."
  ;; dino - modified 20250819-0957
  ;;
  ;; Handle event-stream , assuming json-mode. If guessed-mode is
  ;; text-mode, then it was event-stream. We then presume that the data
  ;; payload is JSON. This is an unchecked assumption, but when the
  ;; content-type is text/event-stream, there is no indication in the
  ;; response of the content type of the "data". A better way would be
  ;; to rely on a "well known" variable configured in the file,
  ;; something like :-event-stream-media-type = json-mode
  ;;
  ;; But for now, I am thinking YAGNI.
  (if (and (eq mode 'text-mode)
           (looking-at "event: message")
           (re-search-forward "^data: " (+ (point) 23) t))
      (progn
        (delete-region (point-min) (point))
        (save-excursion
          (goto-char (point-min))
          (while (search-forward "\r" nil t)
            (replace-match "" t t)))
        'json-mode)
    mode))

(defun restclient--format-response-body (mode)
  "Enable MODE and apply mode-specific formatting to the current buffer."
  (unless (eq mode 'image-mode)
    (funcall (if (fboundp mode) mode #'fundamental-mode))
    (if (fboundp 'font-lock-flush)
        (font-lock-flush)
      (with-no-warnings
        (font-lock-fontify-buffer))))
  (cond
   ((eq mode 'xml-mode)
    (goto-char (point-min))
    (while (search-forward-regexp ">[ \t]*<" nil t)
      (backward-char) (insert "\n"))
    (indent-region (point-min) (point-max)))
   ((eq mode 'image-mode)
    (let ((img (buffer-string)))
      (delete-region (point-min) (point-max))
      (fundamental-mode)
      (insert-image (create-image img nil t))))
   ((eq mode 'json-mode)
    (let ((json-special-chars (remq (assoc ?/ json-special-chars) json-special-chars)))
      (ignore-errors (json-pretty-print-buffer)))
    (restclient--prettify-json-unicode))))

(defun restclient--prettify-response (method url)
  "Format the HTTP response buffer for METHOD and URL by Content-Type."
  (save-excursion
    (let* ((parsed (restclient--strip-headers-and-guess-mode))
           (mode (restclient--unwrap-event-stream (car parsed)))
           (headers (cdr parsed)))
      (when mode
        (restclient--format-response-body mode)
        (goto-char (point-max))
        (or (eq (point) (point-min)) (insert "\n"))
        (let ((hstart (point)))
          (insert method " " url "\n" headers)
          (insert (format "Request duration: %fs\n"
                          (float-time (time-subtract restclient--request-time-end
                                                     restclient--request-time-start))))
          (when (and (not (eq mode 'image-mode)) comment-start)
            (comment-region hstart (point))
            (indent-region hstart (point))))))))

(defun restclient--prettify-json-unicode ()
  "Decode safe \\uXXXX escape sequences in the current JSON buffer.
Skips UTF-16 surrogates, control characters, quotes, and backslashes so
valid JSON syntax is preserved."
  (save-excursion
    (goto-char (point-min))
    (while (re-search-forward "\\\\[Uu]\\([0-9a-fA-F]\\{4\\}\\)" nil t)
      (let* ((match-start (match-beginning 0))
             (preceding-slashes
              (save-excursion
                (goto-char match-start)
                (abs (skip-chars-backward "\\\\"))))
             (code (string-to-number (match-string 1) 16))
             (ch (and (zerop (mod preceding-slashes 2))
                      (>= code #x20)
                      (not (<= #xD800 code #xDFFF))
                      (not (memq code '(?\" ?\\)))
                      (decode-char 'ucs code))))
        (when ch
          (replace-match (char-to-string ch) t t))))))

(defun restclient--http-handle-response (status method url bufname raw stay-in-window &optional extract-commands)
  "Switch to the buffer returned by `url-retrieve'.
The buffer contains the raw HTTP response sent by the server."
  (setq restclient--within-call nil)
  (setq restclient--request-time-end (current-time))
  (if (= (point-min) (point-max))
      (let ((err (plist-get status :error))
            (raw-buf (current-buffer)))
        (when (buffer-live-p raw-buf)
          (kill-buffer raw-buf))
        (if err
            (signal (car err) (cdr err))
          (error "Empty HTTP response from %s" url)))
    (restclient--restore-header-variables)
    (when (buffer-live-p (current-buffer))
      (with-current-buffer (restclient--decode-response
                            (current-buffer)
                            bufname
                            restclient-same-buffer-response)
        (unless raw
          (restclient--prettify-response method url))
        (buffer-enable-undo)
        (run-hooks 'restclient-response-loaded-hook)
        (when extract-commands
          (restclient--process-extract-commands extract-commands))
        (if stay-in-window
            (display-buffer (current-buffer) t)
          (switch-to-buffer-other-window (current-buffer)))))))

(defun restclient--decode-response (raw-http-response-buffer target-buffer-name same-name)
  "Decode the HTTP response using the charset (encoding) specified in the
Content-Type header. If no charset is specified, default to UTF-8."
  (let* ((case-fold-search t)
         (charset-regexp "^content-type:.*charset=\"?\\([-A-Za-z0-9]+\\)\"?")
         (headers-end (with-current-buffer raw-http-response-buffer
                        (save-excursion
                          (goto-char (point-min))
                          (if (re-search-forward "^\r?$" nil t)
                              (point)
                            (point-max)))))
         (image? (with-current-buffer raw-http-response-buffer
                   (save-excursion
                     (goto-char (point-min))
                     (re-search-forward "^content-type:.*image/" headers-end t))))
         (encoding (with-current-buffer raw-http-response-buffer
                     (save-excursion
                       (goto-char (point-min))
                       (if (re-search-forward charset-regexp headers-end t)
                           (intern (downcase (match-string 1)))
                         'utf-8)))))
    (if image?
        ;; Don't attempt to decode. Instead, just switch to the raw HTTP response buffer and
        ;; rename it to target-buffer-name.
        (with-current-buffer raw-http-response-buffer
          ;; We have to kill the target buffer if it exists, or `rename-buffer'
          ;; will raise an error.
          (let ((final-name (if same-name
                                (progn
                                  (when (get-buffer target-buffer-name)
                                    (kill-buffer target-buffer-name))
                                  target-buffer-name)
                              (generate-new-buffer-name target-buffer-name))))
            (rename-buffer final-name))
          raw-http-response-buffer)
      ;; Else, switch to the new, empty buffer that will contain the decoded HTTP
      ;; response. Set its encoding, copy the content from the unencoded
      ;; HTTP response buffer and decode.
      (let ((decoded-http-response-buffer
             (get-buffer-create
              (if same-name target-buffer-name (generate-new-buffer-name target-buffer-name)))))
        (with-current-buffer decoded-http-response-buffer
          (setq buffer-file-coding-system encoding)
          (save-excursion
            (erase-buffer)
            (insert-buffer-substring raw-http-response-buffer))
          (kill-buffer raw-http-response-buffer)
          (condition-case nil
              (decode-coding-region (point-min) (point-max) encoding)
            (error
             (message (concat "Error when trying to decode http response with encoding: "
                              (symbol-name encoding)))))
          decoded-http-response-buffer)))))

(defconst restclient--method-url-regexp
  "^\\(GET\\|POST\\|DELETE\\|PUT\\|HEAD\\|OPTIONS\\|PATCH\\) \\(.*\\)$")

(defconst restclient--header-regexp
  "^\\([^ :]+\\): \\(.*\\)$")

(defconst restclient--var-regexp
  "^\\(:[^: ]+\\)\\s-+\\(:?\\)=\\s-+\\(.+\\)$")

(defconst restclient--evar-regexp
  "^\\(:[^: ]+\\)\\s-+:=\\s-+\\(.+\\)$")

(defun restclient--current-min ()
  "Return the start position of the current request block."
  (save-excursion
    (beginning-of-line)
    (if (looking-at "^#")
        (if (re-search-forward "^[^#]" (point-max) t)
            (line-beginning-position) (point-max))
      (if (re-search-backward "^#" (point-min) t)
          (line-beginning-position 2)
        (point-min)))))

(defun restclient--current-max ()
  "Return the end position of the current request block."
  (save-excursion
    (if (re-search-forward "^#" (point-max) t)
        (max (- (line-beginning-position) 1) 1)
      (point-max))))

(defun restclient--replace-all-in-string (replacements s)
  "Replace all keys from REPLACEMENTS alist with their values in S."
  (if replacements
      (replace-regexp-in-string (regexp-opt (mapcar 'car replacements))
                                (lambda (key)
                                  (or (cdr (assoc key replacements))
                                      key))
                                s nil t)
    s))


(defun restclient--replace-all-in-header (replacements header)
  "Apply REPLACEMENTS to the value of HEADER cons cell."
  (cons (car header)
        (restclient--replace-all-in-string replacements (cdr header))))

(defun restclient--replace-all-in-headers (replacements headers)
  "Apply REPLACEMENTS to all header values in HEADERS."
  (mapcar (apply-partially 'restclient--replace-all-in-header replacements) headers))

(defun restclient--unique-vars (vars)
  "Return VARS deduplicated by key, keeping the first occurrence of each."
  (let ((unique-keys (delete-dups (mapcar 'car vars))))
    (mapcar (lambda (key) (assoc key vars)) unique-keys)))

(defun restclient--find-vars-before-point ()
  "Return an alist of restclient variables defined before point."
  (let ((vars nil)
        (bound (point)))
    (save-excursion
      (goto-char (point-min))
      (while (search-forward-regexp restclient--var-regexp bound t)
        (let ((name (buffer-substring-no-properties (match-beginning 1) (match-end 1)))
              (should-eval (> (length (match-string 2)) 0))
              (value (buffer-substring-no-properties (match-beginning 3) (match-end 3))))
          (condition-case err
              (setq vars (cons
                          (cons name (if should-eval
                                         (restclient--eval-var-expr value vars)
                                       (restclient--replace-all-in-string vars value)))
                          vars))
            (error
             (message "Variable setting failed: %s" (cadr err))))))
      (restclient--unique-vars vars))))

(defun restclient-var (name)
  "Return the value of a var with NAME in the restclient context.
Often used inside single-line `:=' variable expressions, where calls to
`restclient-var' are rewritten to `restclient--var0'.

Usage example:
   :auth := (concat (restclient-var \":user\") \":\" (restclient-var \":pwd\"))"
  (let ((vars (restclient--find-vars-before-point)))
    (cdr (assoc name vars))))

(defun restclient--var0 (name)
  "Like `restclient-var', but using the current known set of vars.
For internal use."
  (cdr (assoc name restclient--current-vars)))

(defun restclient--eval-var-expr (string vars)
  "Evaluate a string as an expression given a known set of variables."
  (let ((restclient--current-vars vars)
        (doctored-string (replace-regexp-in-string "\\_<restclient-var\\_>" "restclient--var0" string t t)))
    (with-output-to-string (princ (eval (read doctored-string))))))

(defun restclient--find-extract-commands (&optional end-pos)
  "Find all `# rc-extract' commands immediately following END-POS.
Defaults END-POS to `restclient--current-max'."
  (save-excursion
    (goto-char (or end-pos (restclient--current-max)))
    (unless (eobp) (forward-line 1))
    (let ((commands '())
          (extract-re "^\\s-*#\\s-*rc-extract\\s-+\\(:[^: ]+\\)\\s-*=\\s-*\\$(\\(.*\\))")
          (comment-re "^\\s-*#")
          (empty-comment-re "^\\s-*#\\s-*$"))
      (catch 'stop-scanning
        (while (and (not (eobp)) (looking-at comment-re))
          (if (looking-at extract-re)
              (let ((varname (match-string-no-properties 1))
                    (command (match-string-no-properties 2)))
                (push (list varname (string-trim command)) commands))
            ;; not an extract comment
            (unless (looking-at empty-comment-re)
              ;; not an empty comment either, so stop
              (throw 'stop-scanning nil)))
          (forward-line 1)))
      (nreverse commands))))

(defun restclient--parse-request-at-point ()
  "Parse the HTTP request block at point into a plist, or return nil.
Keys: `:method', `:url', `:headers', `:entity', `:extracts'."
  (save-excursion
    (goto-char (restclient--current-min))
    (let ((cmax (restclient--current-max)))
      (when (re-search-forward restclient--method-url-regexp cmax t)
        (let ((method (buffer-substring-no-properties (match-beginning 1) (match-end 1)))
              (url (buffer-substring-no-properties (match-beginning 2) (match-end 2)))
              (headers '()))
          (forward-line)
          (while (and (< (point) cmax)
                      (re-search-forward restclient--header-regexp
                                         (min (line-end-position) cmax) t))
            (setq headers (cons (cons (buffer-substring-no-properties (match-beginning 1) (match-end 1))
                                      (buffer-substring-no-properties (match-beginning 2) (match-end 2)))
                                headers))
            (forward-line))
          (setq headers (nreverse headers))
          (when (looking-at "^\\s-*$")
            (forward-line))
          (let* ((entity (string-trim-right (buffer-substring-no-properties (min (point) cmax) cmax)))
                 (vars (restclient--find-vars-before-point))
                 (url (restclient--replace-all-in-string vars url))
                 (headers (restclient--replace-all-in-headers vars headers))
                 (entity (restclient--replace-all-in-string vars entity))
                 ;; dino - modified 20241105-1500
                 ;; To compactify json optionally.
                 ;; This is necessary for some API servers. (5g Apigee portals,
                 ;; Google Cloud Logging, others?)
                 (ctype-hdr (cdr (assoc-string "content-type" headers t)))
                 ;; rely on a well-known variable
                 (compact-var (cdr (assoc ":-compact-json" vars)))
                 (want-compact-json (let ((case-fold-search t))
                                      (and
                                       (not (string-empty-p entity))
                                       ctype-hdr
                                       compact-var
                                       (string-match-p "^application/json" ctype-hdr)
                                       (string-match-p "^true$" compact-var)))))
            (when want-compact-json
              (setq entity
                    (with-temp-buffer
                      (insert entity)
                      (goto-char (point-min))
                      (json-serialize (json-parse-buffer)))))
            (list :method method
                  :url url
                  :headers headers
                  :entity entity
                  :extracts (restclient--find-extract-commands cmax))))))))

(defun restclient--shell-quote-single (s)
  "Wrap S in POSIX single quotes, escaping any embedded single quotes."
  (concat "'" (replace-regexp-in-string "'" "'\\''" s t t) "'"))

(defun restclient-copy-curl-command ()
  "Formats the request as a curl command and copies the command to the clipboard."
  (interactive)
  (when-let ((req (restclient--parse-request-at-point)))
    (let ((method (plist-get req :method))
          (url (plist-get req :url))
          (headers (plist-get req :headers))
          (entity (plist-get req :entity)))
      (kill-new (format "curl -i %s -X %s \\\n %s%s"
                        (mapconcat (lambda (header)
                                     (format "-H %s \\\n"
                                             (restclient--shell-quote-single
                                              (format "%s: %s" (car header) (cdr header)))))
                                   headers " ")
                        method
                        (restclient--shell-quote-single url)
                        (if (> (string-width entity) 0)
                            (format "\\\n -d %s" (restclient--shell-quote-single entity)) "")))
      (message "curl command copied to clipboard."))))

(defun restclient--strip-surrounding-quotes (str)
  "Remove surrounding quotes from STR if it begins and ends with them.
Returns the original string if conditions aren't met."
  (if (and (stringp str)
           (>= (length str) 2)
           (string-prefix-p "\"" str)
           (string-suffix-p "\"" str))
      (substring str 1 -1)
    str))


(defun restclient--process-extract-commands (commands)
  "Process extract commands, adding all results as a single kill-ring entry."
  (when commands
    (let ((response-buffer (current-buffer))
          (temp-buffer (generate-new-buffer " *rc-temp-filtered*")))
      (unwind-protect
          (let ((results '()))
            (with-current-buffer temp-buffer
              (insert-buffer-substring response-buffer)
              (goto-char (point-min))
              (flush-lines "^//" (point-min) (point-max)))

            ;; 2. Loop through commands and collect results into the `results` list
            (dolist (command-spec commands)
              (let* ((varname (car command-spec))
                     (command (cadr command-spec))
                     (output-buffer (generate-new-buffer " *rc-extract-output*")))
                (unwind-protect
                    (let ((exit-code
                           (with-current-buffer temp-buffer
                             (shell-command-on-region (point-min) (point-max) command output-buffer nil))))
                      (with-current-buffer output-buffer
                        (let ((result (string-trim (buffer-substring-no-properties (point-min) (point-max)))))
                          (if (and (integerp exit-code) (zerop exit-code))
                              (push (format "%s = %s" varname
                                            (restclient--strip-surrounding-quotes result)) results)
                            (message "rc-extract failed for %s (exit %s): %s"
                                     varname exit-code result)))))
                  (when (buffer-live-p output-buffer)
                    (kill-buffer output-buffer)))))

            (when results
              (kill-new (concat (mapconcat #'identity (nreverse results) "\n") "\n"))
              (message "rc-extract: yank to get all extracted variables.")))

        (when (buffer-live-p temp-buffer)
          (kill-buffer temp-buffer))))))

;;;###autoload
(defun restclient-http-send-current (&optional raw stay-in-window)
  "Sends current request.
Optional argument RAW don't reformat response if t.
Optional argument STAY-IN-WINDOW do not move focus to response buffer if t."
  (interactive)
  (when-let ((req (restclient--parse-request-at-point)))
    (restclient-http-do (plist-get req :method)
                        (plist-get req :url)
                        (plist-get req :headers)
                        (plist-get req :entity)
                        raw
                        stay-in-window
                        (plist-get req :extracts))))

;;;###autoload
(defun restclient-http-send-current-raw ()
  "Sends current request and get raw result (no reformatting or syntax
highlight of XML, JSON or images)."
  (interactive)
  (restclient-http-send-current t))

;;;###autoload
(defun restclient-http-send-current-stay-in-window ()
  "Send current request and keep focus in request window."
  (interactive)
  (restclient-http-send-current nil t))

(defun restclient-jump-next ()
  "Jump to next request in buffer."
  (interactive)
  (let ((last-min nil))
    (while (not (eq last-min (goto-char (restclient--current-min))))
      (goto-char (restclient--current-min))
      (setq last-min (point))))
  (goto-char (+ (restclient--current-max) 1))
  (goto-char (restclient--current-min)))

(defun restclient-jump-prev ()
  "Jump to previous request in buffer."
  (interactive)
  (let* ((current-min (restclient--current-min))
         (end-of-entity
          (save-excursion
            (progn (goto-char (restclient--current-min))
                   (while (and (or (looking-at "^\\s-*\\(#.*\\)?$")
                                   (eq (point) current-min))
                               (not (eq (point) (point-min))))
                     (forward-line -1)
                     (beginning-of-line))
                   (point)))))
    (when (or (not (eq (point-min) end-of-entity))
              (save-excursion
                (goto-char (point-min))
                (not (looking-at "^\\s-*\\(#.*\\)?$"))))
      (goto-char end-of-entity)
      (goto-char (restclient--current-min)))))

(defun restclient-mark-current ()
  "Mark current request."
  (interactive)
  (goto-char (restclient--current-min))
  (set-mark-command nil)
  (goto-char (restclient--current-max))
  (when (and (> (point) (mark)) (eq (char-before) ?\n))
    (backward-char 1))
  (setq deactivate-mark nil))

(defvar restclient-mode-keywords
  (list (list restclient--method-url-regexp '(1 font-lock-keyword-face) '(2 font-lock-function-name-face))
        (list restclient--header-regexp '(1 font-lock-variable-name-face) '(2 font-lock-string-face))
        (list restclient--evar-regexp '(1 font-lock-preprocessor-face) '(2 font-lock-function-name-face))
        (list restclient--var-regexp '(1 font-lock-preprocessor-face) '(3 font-lock-string-face))
        ))

(defvar restclient-mode-syntax-table
  (let ((table (make-syntax-table)))
    (modify-syntax-entry ?\# "<" table)
    (modify-syntax-entry ?\n ">#" table)
    table))

(defvar restclient-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'restclient-http-send-current)
    (define-key map (kbd "C-c C-r") #'restclient-http-send-current-raw)
    (define-key map (kbd "C-c C-v") #'restclient-http-send-current-stay-in-window)
    (define-key map (kbd "C-c C-n") #'restclient-jump-next)
    (define-key map (kbd "C-c C-p") #'restclient-jump-prev)
    (define-key map (kbd "C-c C-.") #'restclient-mark-current)
    (define-key map (kbd "C-c C-u") #'restclient-copy-curl-command)
    map)
  "Keymap for `restclient-mode'.")

;;;###autoload
(define-derived-mode restclient-mode fundamental-mode "REST Client"
  "Turn on restclient mode."
  (set (make-local-variable 'comment-start) "# ")
  (set (make-local-variable 'comment-start-skip) "# *")
  (set (make-local-variable 'comment-column) 48)
  (set (make-local-variable 'font-lock-defaults) '(restclient-mode-keywords)))


(provide 'restclient)
;;; restclient.el ends here
