;;; dc-timestamp.el --- Insert and cycle timestamp strings  -*- coding: utf-8; lexical-binding: t; -*-

;;; Commentary:
;; Utility functions for inserting timestamps into files while cycling through
;; various formats (YYYYMMDD-HHMM, long form, ISO 8601, etc.).

;;; Code:

(defconst dc-ts--punctuation-regex "[\\!\?\"\.'#$%&*+/;<=>@^`|~]"
  "Regexp for punctuation.")

(defconst dc-ts--monthnames-and-numbers
  '(("jan" . 1) ("feb" . 2) ("mar" . 3)
    ("apr" . 4) ("may" . 5) ("jun" . 6)
    ("jul" . 7) ("aug" . 8) ("sep" . 9)
    ("oct" . 10) ("nov" . 11) ("dec" . 12)
    ("january" . 1) ("february" . 2)
    ("march" . 3) ("april" . 4) ("june" . 6)
    ("july" . 7) ("august" . 8)
    ("september" . 9) ("october" . 10)
    ("november" . 11) ("december" . 12)))

(defconst dc-ts--time-formats
  '(("%Y%m%d-%H%M"
     "\\(\\(19\\|20\\)[0-9]\\{2\\}\\)\\([0-9]\\{2\\}\\)\\([0-9]\\{2\\}\\)-\\([0-9]\\{2\\}\\)\\([0-9]\\{2\\}\\)"
     dc-ts--parse-YYYYMMDDHHMM-time)
    ("%A, %e %B %Y, %H:%M"
     "\\(Sunday\\|Monday\\|Tuesday\\|Wednesday\\|Thursday\\|Friday\\|Saturday\\), +\\([0-9]\\{1,2\\}\\) \\([A-Za-z]\\{3,14\\}\\) \\(\\(19\\|20\\)[0-9]\\{2\\}\\), \\([0-9]\\{2\\}\\):\\([0-9]\\{2\\}\\)"
     dc-ts--parse-rfc822-time)
    ("%Y %B %e"
     "\\(\\(19\\|20\\)[0-9]\\{2\\}\\) \\([A-Za-z]\\{3,14\\}\\) +\\([0-9]\\{1,2\\}\\)"
     dc-ts--parse-YBe-time)
    ("%H:%M:%S"
     "\\([0-9]\\{2\\}\\):\\([0-9]\\{2\\}\\):\\([0-9]\\{2\\}\\)"
     dc-ts--parse-HMS-time)
    ("%Y-%m-%dT%H:%M:%S"
     "\\(\\(19\\|20\\)[0-9]\\{2\\}\\)-\\([0-9]\\{2\\}\\)-\\([0-9]\\{2\\}\\)T\\([0-9]\\{2\\}\\):\\([0-9]\\{2\\}\\):\\([0-9]\\{2\\}\\)"
     dc-ts--parse-YmdHMS-time))
  "List of (FORMAT REGEX PARSER) entries for `dc-ts/insert-timeofday'.")

;; The parsers below fill any fields omitted by a format (e.g. seconds in
;; YYYYMMDD-HHMM, or H:M:S in YBe) from `current-time'. This is intentional:
;; `dc-ts/insert-timeofday' checks whether a parsed timestamp is within 10s
;; of now to decide whether repeated invocations should cycle to the next
;; format; defaulting missing seconds to 0 would break cycling past :10.

(defun dc-ts--encode-local-time (seconds minute hour day month year)
  "Encode local time fields with automatic DST detection."
  (encode-time (list seconds minute hour day month year nil -1 nil)))

(defun dc-ts--monthname-to-number (monthname)
  "Map MONTHNAME to a month number (1-12), or nil if invalid."
  (cdr (assoc-string (downcase monthname) dc-ts--monthnames-and-numbers)))

(defun dc-ts--parse-YYYYMMDDHHMM-time (str regex)
  "Parse STR matching YYYYMMDD-HHMM REGEX into an Emacs time value."
  (when (string-match regex str 0)
    (let ((dt (decode-time (current-time)))
          (year (string-to-number (match-string 1 str)))
          (month (string-to-number (match-string 3 str)))
          (day (string-to-number (match-string 4 str)))
          (hour (string-to-number (match-string 5 str)))
          (minute (string-to-number (match-string 6 str))))
      (dc-ts--encode-local-time (nth 0 dt) minute hour day month year))))

(defun dc-ts--parse-rfc822-time (str regex)
  "Parse STR matching long weekday/date REGEX into an Emacs time value."
  (when (string-match regex str 0)
    (when-let* ((month (dc-ts--monthname-to-number (match-string 3 str))))
      (let ((dt (decode-time (current-time)))
            (day (string-to-number (match-string 2 str)))
            (year (string-to-number (match-string 4 str)))
            (hour (string-to-number (match-string 6 str)))
            (minute (string-to-number (match-string 7 str))))
        (dc-ts--encode-local-time (nth 0 dt) minute hour day month year)))))

(defun dc-ts--parse-YBe-time (str regex)
  "Parse STR matching \"YYYY Month D\" REGEX into an Emacs time value."
  (when (string-match regex str 0)
    (when-let* ((month (dc-ts--monthname-to-number (match-string 3 str))))
      (let ((dt (decode-time (current-time)))
            (year (string-to-number (match-string 1 str)))
            (day (string-to-number (match-string 4 str))))
        (dc-ts--encode-local-time (nth 0 dt) (nth 1 dt) (nth 2 dt) day month year)))))

(defun dc-ts--parse-HMS-time (str regex)
  "Parse STR matching HH:MM:SS REGEX into an Emacs time value."
  (when (string-match regex str 0)
    (let ((dt (decode-time (current-time)))
          (hour (string-to-number (match-string 1 str)))
          (minute (string-to-number (match-string 2 str)))
          (seconds (string-to-number (match-string 3 str))))
      (dc-ts--encode-local-time seconds minute hour (nth 3 dt) (nth 4 dt) (nth 5 dt)))))

(defun dc-ts--parse-YmdHMS-time (str regex)
  "Parse STR matching ISO 8601 REGEX into an Emacs time value."
  (when (string-match regex str 0)
    (let ((year (string-to-number (match-string 1 str)))
          (month (string-to-number (match-string 3 str)))
          (day (string-to-number (match-string 4 str)))
          (hour (string-to-number (match-string 5 str)))
          (minute (string-to-number (match-string 6 str)))
          (seconds (string-to-number (match-string 7 str))))
      (dc-ts--encode-local-time seconds minute hour day month year))))

(defun dc-ts--maybe-delete-time-string-looking-forward ()
  "If point is looking at a known time string, delete it.
Return (INDEX . DELETED-STRING) on match, or nil otherwise."
  (let ((ix 0)
        found)
    (while (and (< ix (length dc-ts--time-formats))
                (not found))
      (let ((regex (nth 1 (nth ix dc-ts--time-formats))))
        (if (looking-at regex)
            (let ((deleted (buffer-substring-no-properties (match-beginning 0) (match-end 0))))
              (delete-region (match-beginning 0) (match-end 0))
              (setq found (cons ix deleted)))
          (setq ix (1+ ix)))))
    found))

(defun dc-ts--maybe-delete-time-string-under-point ()
  "If point is on a known time string, delete it.
Return (INDEX . DELETED-STRING) on match, or nil otherwise."
  (save-excursion
    (save-match-data
      (or
       ;; 1. try current position.
       (dc-ts--maybe-delete-time-string-looking-forward)
       ;; 2. try searching back to punctuation.
       (and (re-search-backward dc-ts--punctuation-regex (line-beginning-position) t)
            (progn (forward-char)
                   (dc-ts--maybe-delete-time-string-looking-forward)))
       ;; 3. try searching back to whitespace.
       (and (re-search-backward "[[:space:]]" (line-beginning-position) t)
            (progn (forward-char)
                   (dc-ts--maybe-delete-time-string-looking-forward)))
       ;; 4. move back to BOL, try there.
       (progn
         (beginning-of-line)
         (dc-ts--maybe-delete-time-string-looking-forward))))))

(defun dc-ts--time-is-within-seconds (the-time delta-seconds)
  "Return non-nil if THE-TIME is within DELTA-SECONDS of `current-time'."
  (< (abs (float-time (time-subtract (current-time) the-time))) delta-seconds))

(defun dc-ts/insert-timeofday (&optional arg)
  "Insert a string representing the time of day at point.
In `text-mode', starts with:
  Tuesday, 20 August 2013, 08:48

Otherwise, starts with:
  20130820-0848

If invoked while point is on a timestamp string, updates it using the
same format. Repeated invocations within 10 seconds cycle through the
formats in `dc-ts--time-formats'. Point is placed at the beginning of
the newly inserted timestamp. With prefix ARG (or in minibuffer/wdired),
always inserts the default YYYYMMDD-HHMM format."
  (interactive "P")
  (cond
   ((or (window-minibuffer-p) (equal major-mode 'wdired-mode) arg)
    (let ((time-format (car (nth 0 dc-ts--time-formats))))
      (save-excursion
        (insert (format-time-string time-format)))))
   (t
    (let* ((deleted (dc-ts--maybe-delete-time-string-under-point))
           (ix (car deleted))
           (deleted-str (cdr deleted)))
      (when (numberp ix)
        (let* ((entry (nth ix dc-ts--time-formats))
               (previous-time (funcall (nth 2 entry) deleted-str (nth 1 entry))))
          (when (and previous-time
                     (not (dc-ts--time-is-within-seconds previous-time 10)))
            (setq ix (1- ix)))))

      (setq ix (if (numberp ix) (1+ ix)
                 (if (equal major-mode 'text-mode) 1 0)))

      (when (>= ix (length dc-ts--time-formats))
        (setq ix 0))

      (let ((orig-point (point)))
        (insert (format-time-string (car (nth ix dc-ts--time-formats))))
        (push-mark)
        (goto-char orig-point))))))

;; On Sunday, 7 December 2025, calling this interactively had a 10-13s delay
;; that vanished after restarting Emacs (likely an unrelated transient issue).
(defun dc-ts/insert-currentTimeMillis ()
  "Insert current Unix epoch time in milliseconds (like Java currentTimeMillis)."
  (interactive)
  (let* ((time-float (float-time))
         (millis-float (* time-float 1000.0))
         (millis-int (truncate millis-float)))
    (insert (number-to-string millis-int))))

(provide 'dc-timestamp)

;;; dc-timestamp.el ends here
