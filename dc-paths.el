;;; dc-paths.el --- Path, environment, and external executable utilities  -*- coding: utf-8; lexical-binding: t; -*-

;; Author: Dino Chiesa
;; Created: Wed, 17 Jul 2013
;; Version: 2026.11.22
;; Keywords: utility path environment
;; License: New BSD

;;; Commentary:
;;
;; Utilities for normalizing filesystem paths, configuring `exec-path' and
;; the PATH environment variable across Windows and POSIX systems, locating
;; NVM-managed Node.js binaries, and discovering external language servers.
;;

;;; Code:

(require 'subr-x)
(require 'seq)

(defvar eglot-server-programs)

;;; Path Normalization & exec-path

(defun dc-paths/find-executable-in-paths (filename search-paths)
  "Find FILENAME in one of the given SEARCH-PATHS.
Return the fully-qualified path if found, or nil otherwise."
  (let ((found nil))
    (while (and search-paths (not found))
      (let* ((dir (expand-file-name (car search-paths)))
             (target (file-name-concat dir filename)))
        (if (file-executable-p target)
            (setq found target)
          (setq search-paths (cdr search-paths)))))
    found))

(defun dc-paths/normalize-path (path for-exec-path)
  "Canonicalize PATH for comparison, handling Windows specifics.
Ensures lowercase drive letter, consistent slashes (forward slashes when
FOR-EXEC-PATH is non-nil, backslashes otherwise), and no trailing slash."
  (let ((canonical-path (directory-file-name (file-truename path))))
    (if (eq system-type 'windows-nt)
        (let* ((p (dc-paths--maybe-convert-path-slashes canonical-path for-exec-path))
               (drive-match (string-match "^\\([a-zA-Z]\\):" p)))
          (if drive-match
              (concat (downcase (substring p (match-beginning 1) (match-end 1)))
                      (substring p (match-end 1)))
            p))
      canonical-path)))

(defun dc-paths--maybe-convert-path-slashes (path for-exec-path)
  "On Windows, convert a PATH to the preferred display format.
Uses forward slashes if FOR-EXEC-PATH is non-nil, or backslashes otherwise,
preserving original drive letter casing."
  (if (eq system-type 'windows-nt)
      (if for-exec-path
          (let* ((p (replace-regexp-in-string "\\\\" "/" path t t))
                 (p (replace-regexp-in-string "//+" "/" p t t)))
            p)
        (let* ((p (replace-regexp-in-string "/" "\\" path t t))
               (p (replace-regexp-in-string "\\\\+" "\\" p t t)))
          p))
    path))

(defun dc-paths/normalize-and-dedupe (path-list for-exec-path)
  "Normalize and deduplicate a list of paths, preserving order (first occurrence
wins). Filters out non-existent directories. Uses `dc-paths/normalize-path' for
comparison."
  (let ((seen-normalized-paths (make-hash-table :test 'equal))
        (result-paths '()))
    (dolist (path path-list)
      (when (and (stringp path) (not (string-empty-p path)))
        (let* ((truename-path (file-truename path)))
          (when (file-directory-p truename-path)
            (let ((normalized-path (dc-paths/normalize-path truename-path for-exec-path)))
              (unless (gethash normalized-path seen-normalized-paths)
                (puthash normalized-path t seen-normalized-paths)
                (push normalized-path result-paths)))))))
    (nreverse result-paths)))

(defun dc-paths--reorder-list (list predicate)
  "Reorder LIST so that elements satisfying PREDICATE come first.
Returns a new list with elements reordered according to PREDICATE."
  (let (matches non-matches)
    (dolist (item list)
      (if (funcall predicate item)
          (push item matches)
        (push item non-matches)))
    (nconc (nreverse matches) (nreverse non-matches))))

(defun dc-paths--preferred-path-entry ()
  "Return a predicate that returns non-nil for preferred paths on Windows.
Prefers the Git usr/bin directory and the ~/bin directory."
  (let* ((home (getenv "HOME"))
         (home-bin (when (and home (not (string-empty-p home)))
                     (concat (dc-paths/normalize-path home t) "/bin"))))
    (lambda (entry)
      (let ((case-fold-search (eq system-type 'windows-nt)))
        (or
         (string-match-p (regexp-quote "Git/usr/bin") entry)
         (and home-bin (string-equal entry home-bin)))))))

(defun dc-paths/maybe-reorder-exec-path-entries ()
  "Reorder `exec-path' entries to ensure preferred directories take precedence on
Windows."
  (setq exec-path (dc-paths--reorder-list exec-path (dc-paths--preferred-path-entry))))

;;; NVM Discovery

(defun dc-paths--filename-if-exists (file-or-dir-name)
  "Return FILE-OR-DIR-NAME if it exists, otherwise nil."
  (and file-or-dir-name
       (file-exists-p file-or-dir-name)
       file-or-dir-name))

(defun dc-paths--get-or-guess-nvm-dir ()
  "Get the NVM home directory based on environment variables or common locations."
  (cond
   ((eq system-type 'windows-nt)
    (or
     (getenv "NVM_HOME")
     (dc-paths--filename-if-exists "c:/ProgramData/nvm")
     (dc-paths--filename-if-exists (concat (getenv "HOME") "\\AppData\\Roaming\\nvm"))))
   (t
    (or
     (dc-paths--filename-if-exists (getenv "NVM_DIR"))
     (and (getenv "HOME")
          (or (dc-paths--filename-if-exists (concat (getenv "HOME") "/.config/nvm"))
              (dc-paths--filename-if-exists (concat (getenv "HOME") "/.nvm"))))))))

(defun dc-paths/find-nvm-bin-dir ()
  "Find the NVM-managed nodejs bin directory by respecting default or active
version. Works on Windows (nvm4w) and Linux (nvm)."
  (if (eq system-type 'windows-nt)
      (let ((symlink-path (or (getenv "NVM_SYMLINK")
                              "C:\\nvm4w\\nodejs")))
        (if (file-exists-p symlink-path)
            (file-name-as-directory (expand-file-name symlink-path))
          (message "NVM symlink not found at %s" symlink-path)
          nil))
    (when-let* ((nvm-dir (dc-paths--get-or-guess-nvm-dir)))
      (let* ((default-alias (expand-file-name "alias/default" nvm-dir))
             (nodes-dir (expand-file-name "versions/node" nvm-dir))
             (alias-ver (when (file-exists-p default-alias)
                          (with-temp-buffer
                            (insert-file-contents default-alias)
                            (string-trim (buffer-string)))))
             (ver-prefix (and alias-ver (string-remove-prefix "v" alias-ver)))
             (matched-dir
              (when (and ver-prefix (file-directory-p nodes-dir))
                (let ((candidates
                       (directory-files
                        nodes-dir t
                        (concat "\\`v?" (regexp-quote ver-prefix) "\\(?:\\.\\|\\'\\)"))))
                  (car (last (sort candidates
                                   (lambda (a b)
                                     (version< (string-remove-prefix "v" (file-name-nondirectory a))
                                               (string-remove-prefix "v" (file-name-nondirectory b))))))))))
             (bin-path (and matched-dir (expand-file-name "bin" matched-dir)))
             (current-path (expand-file-name "current/bin" nvm-dir)))
        (cond
         ((and bin-path (file-exists-p bin-path))
          (file-name-as-directory bin-path))
         ((file-exists-p current-path)
          (file-name-as-directory current-path))
         (t nil))))))

(defun dc-paths/fixup-dirs-for-exec-path (paths-file)
  "Read lines from PATHS-FILE and resolve them for inclusion in `exec-path'."
  (if-let* ((file-contents (and (file-exists-p paths-file)
                                (with-temp-buffer
                                  (insert-file-contents paths-file)
                                  (buffer-substring-no-properties (point-min) (point-max)))))
            (lines (mapcar #'string-trim
                           (split-string file-contents "\n" t)))
            (filtered-lines (seq-filter (lambda (s)
                                          (and (not (string-empty-p s))
                                               (not (string-prefix-p "#" s))))
                                        lines))
            (home-dir (replace-regexp-in-string "\\\\" "/" (getenv "HOME")))
            (mapped-lines
             (mapcar (lambda (s)
                       (replace-regexp-in-string "\\$HOME" home-dir s t t))
                     filtered-lines)))
      mapped-lines))

(defun dc-paths/maybe-add-to-exec-path (paths)
  "Normalize and deduplicate `exec-path' and PATH, then append existing PATHS.
Filters out non-existent directories from existing entries and PATHS,
and reorders `exec-path' on Windows so preferred directories come first."
  (let ((path-env-entries (split-string (or (getenv "PATH") "") path-separator t)))
    (let ((exec-path-added-count 0)
          (path-env-added-count 0)
          (exec-path-start-length (length exec-path))
          (path-env-start-length (length path-env-entries))
          (initial-exec-path (dc-paths/normalize-and-dedupe exec-path t))
          (initial-envvar-entries (dc-paths/normalize-and-dedupe path-env-entries nil))
          (exec-path-removed-count 0)
          (path-env-removed-count 0)
          (new-exec-paths-to-append '())
          (envvar-entries-to-append '())
          (normalized-all-exec-paths (make-hash-table :test 'equal))
          (normalized-all-env-paths (make-hash-table :test 'equal)))

      (setq exec-path-removed-count (- exec-path-start-length (length initial-exec-path)))
      (setq path-env-removed-count (- path-env-start-length (length initial-envvar-entries)))

      (dolist (p initial-exec-path)
        (puthash p t normalized-all-exec-paths))
      (dolist (p initial-envvar-entries)
        (puthash p t normalized-all-env-paths))

      (dolist (path paths)
        (when (and (stringp path)
                   (not (string-empty-p path))
                   (file-directory-p path))
          (let* ((truename-path (directory-file-name (file-truename path)))
                 (normalized-for-exec-path (dc-paths/normalize-path truename-path t))
                 (normalized-for-env-var (dc-paths/normalize-path truename-path nil))
                 (current-item-added nil))

            (unless (gethash normalized-for-exec-path normalized-all-exec-paths)
              (puthash normalized-for-exec-path t normalized-all-exec-paths)
              (push normalized-for-exec-path new-exec-paths-to-append)
              (setq exec-path-added-count (1+ exec-path-added-count))
              (setq current-item-added (cons "exec-path" current-item-added)))

            (unless (gethash normalized-for-env-var normalized-all-env-paths)
              (puthash normalized-for-env-var t normalized-all-env-paths)
              (push normalized-for-env-var envvar-entries-to-append)
              (setq path-env-added-count (1+ path-env-added-count))
              (setq current-item-added (cons "PATH" current-item-added)))

            (when current-item-added
              (message "add %s to %s" truename-path current-item-added)))))

      (setq exec-path (append initial-exec-path (nreverse new-exec-paths-to-append)))
      (when (eq system-type 'windows-nt)
        (dc-paths/maybe-reorder-exec-path-entries))
      (setenv "PATH" (mapconcat #'identity (append initial-envvar-entries (nreverse envvar-entries-to-append)) path-separator))
      (message "dc-paths/maybe-add-to-exec-path: exec-path: -%d/+%d (total %d), PATH: -%d/+%d (total %d)"
               exec-path-removed-count exec-path-added-count (length exec-path)
               path-env-removed-count path-env-added-count (+ (length initial-envvar-entries) path-env-added-count)))))

;; removed , not used?   2026-12-19
;; (defun dc-paths/get-env-setting (env-filename keyname)
;;   "Read a properties or .env file and return value for KEYNAME."
;;   (let ((expanded-fname (expand-file-name env-filename)))
;;     (if (file-exists-p expanded-fname)
;;         (with-temp-buffer
;;           (insert-file-contents expanded-fname)
;;           (goto-char (point-min))
;;           (when (re-search-forward
;;                  (concat "^" (regexp-quote keyname) "\\s*[:=]\\s*\\(.*\\)")
;;                  nil t)
;;             (string-trim-right (match-string 1))))
;;       (error "Cannot find that file: %s" env-filename))))

;;; VSCode / Eglot

(defvar dc-paths--vscode-lang-server-programs
  '(((css-mode css-ts-mode) . "css-language-features/server/dist/node/cssServerMain.js")
    (html-mode . "html-language-features/server/dist/node/htmlServerMain.js")
    (json-mode . "json-language-features/server/dist/node/jsonServerMain.js"))
  "Alist of relative locations of language servers in the VSCode install.")

(defun dc-paths/maybe-register-vscode-server-for-eglot (mode-or-modelist)
  "Register a VSCode language server in `eglot-server-programs', if available."
  (when (boundp 'eglot-server-programs)
    (if-let* ((relative-program-location
               (alist-get mode-or-modelist dc-paths--vscode-lang-server-programs nil nil #'equal))
              (vscode-extensions-dir
               (cond
                ((eq system-type 'windows-nt)
                 (file-name-concat (getenv "HOME")
                                   "AppData/Local/Programs/Microsoft VS Code/resources/app/extensions"))
                ((eq system-type 'darwin)
                 "/Applications/Visual Studio Code.app/Contents/Resources/app/extensions")
                (t
                 "/usr/share/code/resources/app/extensions")))
              (vscode-server-program-fqpath
               (file-name-concat vscode-extensions-dir relative-program-location)))
        (when (file-exists-p vscode-server-program-fqpath)
          (add-to-list 'eglot-server-programs
                       `(,mode-or-modelist
                         . ,(list "node" vscode-server-program-fqpath "--stdio")))))))

(provide 'dc-paths)

;;; dc-paths.el ends here
