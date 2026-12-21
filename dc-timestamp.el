;;; dc-timestamp.el --- Insert and cycle timestamp strings  -*- coding: utf-8; lexical-binding: t; -*-
;;
;; Author     : Dino Chiesa <dpchiesa@hotmail.com>
;; Keywords   : convenience, calendar

;;; Commentary:
;;
;; Interactive commands for inserting timestamps at point:
;;
;; - `dc-ts/insert-timeofday': inserts a formatted timestamp (starting with
;;   "%A, %e %B %Y, %H:%M" in `text-mode' and "%Y%m%d-%H%M" otherwise).
;;   Invoking it with point on an existing timestamp updates it in place;
;;   repeated invocations within 10 seconds cycle through the formats in
;;   `dc-ts--time-formats'.  With a prefix argument (or in minibuffer /
;;   `wdired-mode'), always inserts the default "%Y%m%d-%H%M" format.
;;
;; - `dc-ts/insert-currentTimeMillis': inserts the current Unix epoch time
;;   in milliseconds.

;;; Code:

(defconst dc-ts--monthnames-and-numbers
  '(("jan" . 1) ("feb" . 2) ("mar" . 3)
    ("apr" . 4) ("may" . 5) ("jun" . 6)
    ("jul" . 7) ("aug" . 8) ("sep" . 9)
    ("oct" . 10) ("nov" . 11) ("dec" . 12)
    ("january" . 1) ("february" . 2)
    ("march" . 3) ("april" . 4) ("june" . 6)
    ("july" . 7) ("august" . 8)
    ("september" . 9) ("october" . 10)
    ("november" . 11) ("december" . 12))
  "Alist mapping lowercase English month names and abbreviations to 1-12.")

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
  "Encode SECONDS, MINUTE, HOUR, DAY, MONTH, YEAR with automatic DST."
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

(defun dc-ts--maybe-delete-time-string-under-point ()
  "If point is on a valid known time string, delete it and move to its start.
Scans the current line for all formats in `dc-ts--time-formats' that
span point, validates with the format's parser before deleting, and
prefers the longest valid match.  Return (INDEX . PARSED-TIME) on match,
or nil otherwise."
  (let ((orig-point (point))
        (line-beg (line-beginning-position))
        (line-end (line-end-position))
        (best nil)
        (ix 0))
    (save-excursion
      (save-match-data
        (dolist (entry dc-ts--time-formats)
          (let ((regex (nth 1 entry))
                (parser (nth 2 entry)))
            (goto-char line-beg)
            (while (re-search-forward regex line-end t)
              (let ((beg (match-beginning 0))
                    (end (match-end 0)))
                (when (<= beg orig-point end)
                  (let* ((matched (buffer-substring-no-properties beg end))
                         (parsed (save-match-data (funcall parser matched regex))))
                    (when (and parsed
                               (or (null best)
                                   (> (- end beg) (- (nth 3 best) (nth 2 best)))))
                      (setq best (list ix parsed beg end))))))))
          (setq ix (1+ ix)))))
    (when best
      (delete-region (nth 2 best) (nth 3 best))
      (goto-char (nth 2 best))
      (cons (nth 0 best) (nth 1 best)))))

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
   ((or (window-minibuffer-p) (eq major-mode 'wdired-mode) arg)
    (let ((time-format (car (nth 0 dc-ts--time-formats))))
      (save-excursion
        (insert (format-time-string time-format)))))
   (t
    (let* ((found (dc-ts--maybe-delete-time-string-under-point))
           (ix (cond
                ((null found)
                 (if (eq major-mode 'text-mode) 1 0))
                ((dc-ts--time-is-within-seconds (cdr found) 10)
                 (mod (1+ (car found)) (length dc-ts--time-formats)))
                (t
                 (car found))))
           (orig-point (point)))
      (insert (format-time-string (car (nth ix dc-ts--time-formats))))
      (push-mark)
      (goto-char orig-point)))))

;; On Sunday, 7 December 2025, calling this interactively had a 10-13s delay
;; that vanished after restarting Emacs (likely an unrelated transient issue).
(defun dc-ts/insert-currentTimeMillis ()
  "Insert current Unix epoch time in milliseconds (like Java currentTimeMillis)."
  (interactive)
  (insert (number-to-string (car (time-convert nil 1000)))))

(provide 'dc-timestamp)

;;; dc-timestamp.el ends here
