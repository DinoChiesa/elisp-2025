;;; yaml-pretty-mode.el --- Display leading YAML whitespace with bars and dots -*- coding: utf-8; lexical-binding: t; -*-
;;
;; compose-region can be used to replace a region of text with a different character
;; This works from within font-lock to display leading whitespace differently.
;;
;; ps: font-lock is amazingly, enduringly inscrutable.
;;
;; Public Domain - do what you want with this.
;;

;;; Commentary:
;;
;; Buffer-local minor mode that displays leading 2-space indentation in YAML
;; buffers as a dotted bar + middle dot (`┊·').
;;
;; This is a lightweight alternative to `indent-bars-mode' (which can also
;; render dotted bars via `indent-bars-no-stipple-char' set to `?┊').  Do not
;; enable both in the same buffer, as both decorate leading whitespace via
;; font-lock.

;;; Code:

(defgroup yaml-pretty nil
  "Prettify YAML buffers by displaying leading whitespace specially."
  :group 'faces
  :prefix "yaml-pretty-")

(defvar yaml-pretty-ws1 ?┊
  "The character to display for the first space in a 2-space sequence.")

(defvar yaml-pretty-ws2 ?·
  "The character to display for the second space in a 2-space sequence.")

;; ?┊  ;; just right
;; ?·  ;; good
;; ?│  ;; alternative
;; ?⸠  ;; not high enough
;; ?┃  ;; too heavy
;; ?⍿  ;; too short and narrow
;; ?|  ;; not tall enough
;; see http://unicode-search.net/unicode-namesearch.pl?term=VERTICAL

(defface yaml-pretty-leading-ws-face
  '((((class color) (min-colors 8))
     :foreground "grey30"))
  "Face for leading whitespace in a YAML file."
  :group 'yaml-pretty)

(defun yaml-pretty-search-leading-ws (limit)
  "Search for leading whitespace up to LIMIT and compose 2-space pairs.
Intended to be invoked indirectly via font-lock as a matcher; always
returns nil so font-lock does not apply its own face override."
  (save-match-data ;; we don't want font-lock to fontify.
    (while (re-search-forward "^\\(\\(?:  \\)+\\)" limit t)
      (let ((pos (match-beginning 1))
            (end (match-end 1)))
        (with-silent-modifications
          (while (< pos end)
            (compose-region pos (1+ pos) yaml-pretty-ws1)
            (compose-region (1+ pos) (+ pos 2) yaml-pretty-ws2)
            (put-text-property pos (+ pos 2) 'face 'yaml-pretty-leading-ws-face)
            (setq pos (+ pos 2)))))))
  nil)

(defvar yaml-pretty-flock-keywords
  '((yaml-pretty-search-leading-ws . yaml-pretty-leading-ws-face))
  "Font-lock keywords used by `yaml-pretty-mode'.")

;;;###autoload
(define-minor-mode yaml-pretty-mode
  "Display leading 2-space YAML indentation as dotted bars and dots.
This is a buffer-local alternative to `indent-bars-mode'."
  :group 'yaml-pretty
  :init-value nil
  :lighter nil
  :global nil
  (if yaml-pretty-mode
      (font-lock-add-keywords nil yaml-pretty-flock-keywords)
    (font-lock-remove-keywords nil yaml-pretty-flock-keywords)
    (with-silent-modifications
      (decompose-region (point-min) (point-max))))
  ;; re-fontify the entire buffer
  (if (fboundp 'font-lock-flush)
      (font-lock-flush)
    (when font-lock-mode
      (with-no-warnings
        (font-lock-fontify-buffer)))))

(provide 'yaml-pretty-mode)

;;; yaml-pretty-mode.el ends here
