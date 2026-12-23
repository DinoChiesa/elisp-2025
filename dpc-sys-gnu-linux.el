;;; dpc-sys-gnu-linux.el --- functions for GNU/Linux, for Dino.  -*- lexical-binding: t; -*-
;;
;; Author: Dino Chiesa
;;
;;; Commentary:

;;; Code:

;; On gLinux chromebook, setting `initial-frame-alist' is ineffectual. This may be because
;; ChromeOS/Wayland window managers often ignore client-requested top/left/width/height hints.

(setq initial-frame-alist
      '((top . 10) (left . 10)
        (height . 42) (width . 148)))

(when (display-graphic-p)
  (when (find-font (font-spec :name "Noto Mono"))
    (set-frame-font "Noto Mono 11" nil t))
  (when-let* ((emoji-font (seq-find (lambda (f) (find-font (font-spec :name f)))
                                    '("Noto Color Emoji" "Symbola"))))
    (set-fontset-font t 'emoji (font-spec :family emoji-font) nil 'prepend)))

(defvar agent-shell-antigravity-acp-command)
(with-eval-after-load 'agent-shell-antigravity
  (let ((cli "/google/bin/releases/jetski-devs/tools/cli"))
    (when (file-executable-p cli)
      (setq agent-shell-antigravity-acp-command (list cli "acp")))))

(defvar jsonnet-fmt-command)
(with-eval-after-load 'jsonnet-mode
  (let ((fmt (expand-file-name "~/go/bin/jsonnetfmt")))
    (when (file-executable-p fmt)
      (setq jsonnet-fmt-command fmt))))

(provide 'dpc-sys-gnu-linux)
;;; dpc-sys-gnu-linux.el ends here
