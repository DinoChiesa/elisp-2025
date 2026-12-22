;;; lorem.el --- Insert lorem ipsum text at point -*- coding: utf-8; lexical-binding: t; -*-
;;
;; Author: Dino Chiesa
;; Version: 0.2
;; License: Public Domain
;; Created: Sat, 31 Mar 2012  09:29

;;; Commentary:
;;
;; Inserts a random paragraph (3-5 sentences) of lorem ipsum text at point,
;; sourced from `lorem-default-source-file' (default "~/Documents/Lorem.txt")
;; or a custom file chosen with `lorem-set-source-file'.
;;
;; Supports two modes via `lorem-generation-mode':
;; - `random-words' (default): synthesizes sentences from the words in the
;;   source file, matching the input sentences' word-count range.
;; - `verbatim-sentences': picks whole sentences directly from the source file.
;;
;; Entry points:
;; - `lorem-ipsum'            insert a paragraph at point
;; - `lorem-set-source-file'  switch the source text file
;; - `lorem-ipsum-reset'      clear cached data to force re-reading
;;
;; Note: MELPA also hosts a self-contained `lorem-ipsum' package that does
;; not require an external source file and supports inserting sentences,
;; paragraphs, and lists.  This local module is kept because it is tiny and
;; allows customizing the source text in `Lorem.txt'.

;;; Code:

(require 'subr-x)

(defgroup lorem nil
  "Insert lorem ipsum text at point."
  :group 'convenience)

(defcustom lorem-default-source-file
  (expand-file-name
   "Documents/Lorem.txt"
   (if (eq system-type 'windows-nt)
       (or (getenv "USERPROFILE") "~")
     "~"))
  "Default source file for lorem ipsum text."
  :type 'file
  :group 'lorem)

(defcustom lorem-generation-mode 'random-words
  "How `lorem-ipsum' builds paragraphs from the source file.
`random-words' generates new sentences by sampling words from the source
file using the input sentences' length range.
`verbatim-sentences' selects existing sentences directly from the source file."
  :type '(choice (const :tag "Random words" random-words)
                 (const :tag "Verbatim sentences" verbatim-sentences))
  :group 'lorem)

(defvar lorem-text-list nil
  "Cached list of lorem ipsum sentences parsed from the source file.")

(defvar lorem--word-pool nil
  "Cached vector of lowercase words extracted from the source file.")

(defvar lorem--sentence-length-range nil
  "Cached cons (MIN . MAX) of word counts across input sentences.")

(defvar lorem-current-source-file nil
  "Override source file for lorem ipsum text, or nil to use the default.")

(defun lorem-set-source-file (file)
  "Set the source FILE for subsequent `lorem-ipsum' calls."
  (interactive "fSource file: ")
  (lorem-ipsum-reset)
  (setq lorem-current-source-file file))

(defun lorem-ipsum-reset ()
  "Clear cached sentences and words so the source file is re-read on next use."
  (interactive)
  (setq lorem-text-list nil
        lorem--word-pool nil
        lorem--sentence-length-range nil))

(defun lorem--load-sentences (source-file)
  "Read SOURCE-FILE and return a list of non-empty sentences."
  (unless (and source-file (file-readable-p source-file))
    (user-error "Lorem source file not readable: %s" source-file))
  (let (sentences)
    (with-temp-buffer
      (insert-file-contents source-file)
      (goto-char (point-min))
      (let ((beg (point)))
        (while (re-search-forward "[.\n?]" nil t)
          (let ((txt (string-trim (buffer-substring-no-properties beg (point)))))
            (when (> (length txt) 1)
              (unless (or (string-suffix-p "." txt)
                          (string-suffix-p "?" txt))
                (setq txt (concat txt ".")))
              (push txt sentences)))
          (setq beg (point)))))
    (nreverse sentences)))

(defun lorem--ensure-loaded ()
  "Populate cached sentences, word pool, and sentence length range if needed."
  (unless lorem-text-list
    (let* ((source (or lorem-current-source-file lorem-default-source-file))
           (sentences (lorem--load-sentences source))
           words
           min-len
           max-len)
      (when (null sentences)
        (user-error "No sentences found in lorem source file: %s" source))
      (dolist (s sentences)
        (let ((s-words (mapcar #'downcase
                               (split-string s "[^[:alpha:]]+" t))))
          (when s-words
            (let ((count (length s-words)))
              (setq min-len (if min-len (min min-len count) count)
                    max-len (if max-len (max max-len count) count)))
            (setq words (nconc words s-words)))))
      (when (null words)
        (user-error "No words found in lorem source file: %s" source))
      (setq lorem-text-list sentences
            lorem--word-pool (vconcat words)
            lorem--sentence-length-range (cons (max 3 min-len)
                                               (max 3 max-len))))))

(defun lorem--generate-sentence ()
  "Generate a random sentence from `lorem--word-pool'."
  (let* ((min-len (car lorem--sentence-length-range))
         (max-len (cdr lorem--sentence-length-range))
         (target-len (+ min-len (random (1+ (- max-len min-len)))))
         (pool-len (length lorem--word-pool))
         (comma-idx (when (and (>= target-len 8) (zerop (random 2)))
                      (+ 3 (random (- target-len 6)))))
         prev-word
         words)
    (dotimes (i target-len)
      (let ((w (aref lorem--word-pool (random pool-len)))
            (tries 0))
        (while (and (> pool-len 1) (equal w prev-word) (< tries 5))
          (setq w (aref lorem--word-pool (random pool-len))
                tries (1+ tries)))
        (setq prev-word w)
        (when (= i 0)
          (setq w (capitalize w)))
        (when (and comma-idx (= i comma-idx))
          (setq w (concat w ",")))
        (push w words)))
    (concat (mapconcat #'identity (nreverse words) " ") ".")))

;;;###autoload
(defun lorem-ipsum ()
  "Insert one paragraph (3-5 sentences) of lorem ipsum text at point.
Behavior is controlled by `lorem-generation-mode'."
  (interactive)
  (lorem--ensure-loaded)
  (let* ((n-sentences (+ (random 3) 3))
         (len (length lorem-text-list))
         (picked
          (mapcar (lambda (_)
                    (if (eq lorem-generation-mode 'verbatim-sentences)
                        (nth (random len) lorem-text-list)
                      (lorem--generate-sentence)))
                  (number-sequence 1 n-sentences))))
    (insert (mapconcat #'identity picked " "))))

(provide 'lorem)

;;; lorem.el ends here
