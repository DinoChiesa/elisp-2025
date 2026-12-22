;;; tests-for-local-elisp.el --- ERT tests for local dc-* elisp modules  -*- coding: utf-8; lexical-binding: t; -*-

;; Author: Dino Chiesa
;; Keywords: tests

;;; Commentary:
;;
;; Focused ERT unit tests for pure logic and cross-platform helpers in
;; dc-paths.el, dc-edit.el, and dc-utils.el.
;;
;; Run interactively in Emacs:
;;   M-x load-file RET ~/elisp/tests-for-local-elisp.el RET
;;   M-x ert RET dc-test/ RET
;;   (Or filter by module: dc-test/paths-, dc-test/edit-, dc-test/utils-)
;;
;; Run via emacsclient (uses `ert-run-tests-batch' so it won't kill the server):
;;   emacsclient --eval '
;;   (progn
;;     (load "c:/users/dpchi/elisp/tests-for-local-elisp.el" nil t)
;;     (ert-run-tests-batch "dc-test/"))'

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'dc-paths)
(require 'dc-edit)
(require 'dc-utils)
(require 'dc-gemini)
(require 'dc-cloud)
(require 'dc-xml)
(require 'dc-sane-sorting)
(require 'dc-python-extensions)
(require 'elisp-fix-indent)
(require 'dc-timestamp)
(require 'dino-prettierd-cleanup)
(require 'dc-dired)
(require 'auto-insert-plus)
(require 'dc-g3)
(require 'dc-magit-gerrit)
(require 'salted)
(require 'restclient)
(require 'csharp-ts-mode-navigation)
(require 'dcjava)
(require 'lorem)
(require 'dino-netrc)

;;; dc-paths tests

(ert-deftest dc-test/paths-normalize-and-dedupe-first-wins ()
  "First occurrence wins when deduplicating; non-existent dirs are dropped."
  (let* ((tmp (make-temp-file "dc-test-paths-" t))
         (dir-a (file-name-concat tmp "a"))
         (dir-b (file-name-concat tmp "b"))
         (missing (file-name-concat tmp "does-not-exist")))
    (unwind-protect
        (progn
          (make-directory dir-a)
          (make-directory dir-b)
          (let* ((norm-a (dc-paths/normalize-path dir-a t))
                 (norm-b (dc-paths/normalize-path dir-b t))
                 (result (dc-paths/normalize-and-dedupe
                          (list dir-a missing dir-b dir-a) t)))
            (should (equal result (list norm-a norm-b)))
            ;; Empty strings must not resolve to `default-directory'
            (should (equal (dc-paths/normalize-and-dedupe (list "" dir-a "") t)
                           (list norm-a)))))
      (delete-directory tmp t))))

(ert-deftest dc-test/paths-normalize-path-windows-slashes ()
  "On Windows, `dc-paths/normalize-path' lowercases drive letter and normalizes slashes."
  (skip-unless (eq system-type 'windows-nt))
  (let* ((tmp (make-temp-file "dc-test-win-" t)))
    (unwind-protect
        (let ((for-exec (dc-paths/normalize-path tmp t))
              (for-env (dc-paths/normalize-path tmp nil)))
          (should (string-match-p "^[a-z]:/" for-exec))
          (should-not (string-match-p "\\\\" for-exec))
          (should (string-match-p "^[a-z]:\\\\" for-env))
          (should-not (string-match-p "/" for-env)))
      (delete-directory tmp t))))

(ert-deftest dc-test/paths-fixup-dirs-for-exec-path ()
  "Reads non-empty, non-comment lines and expands $HOME."
  (let ((tmp-file (make-temp-file "dc-test-exec-paths-"))
        (process-environment (cons "HOME=/fake/home" process-environment)))
    (unwind-protect
        (progn
          (with-temp-file tmp-file
            (insert "# comment line\n\n  $HOME/bin  \n/usr/local/bin\n# another\n"))
          (should (equal (dc-paths/fixup-dirs-for-exec-path tmp-file)
                         '("/fake/home/bin" "/usr/local/bin"))))
      (delete-file tmp-file))))

(ert-deftest dc-test/paths-maybe-add-to-exec-path ()
  "Deduplicates existing entries and appends only new existing directories."
  (let* ((tmp (make-temp-file "dc-test-maybe-add-" t))
         (dir-a (file-name-concat tmp "a"))
         (dir-b (file-name-concat tmp "b"))
         (missing (file-name-concat tmp "missing")))
    (unwind-protect
        (progn
          (make-directory dir-a)
          (make-directory dir-b)
          (let ((exec-path (list dir-a dir-a missing))
                (process-environment
                 (cons (concat "PATH=" (string-join (list dir-a dir-a missing) path-separator))
                       process-environment)))
            (dc-paths/maybe-add-to-exec-path (list dir-a dir-b missing))
            (should (equal exec-path
                           (list (dc-paths/normalize-path dir-a t)
                                 (dc-paths/normalize-path dir-b t))))
            (should (equal (split-string (getenv "PATH") path-separator)
                           (list (dc-paths/normalize-path dir-a nil)
                                 (dc-paths/normalize-path dir-b nil))))))
      (delete-directory tmp t))))

(ert-deftest dc-test/paths-find-nvm-bin-dir-semver ()
  "Picks highest semver match (v20.10.0 over v20.9.0) on POSIX NVM layout."
  (let* ((tmp (make-temp-file "dc-test-nvm-" t))
         (alias-dir (file-name-concat tmp "alias"))
         (v9-bin (file-name-concat tmp "versions" "node" "v20.9.0" "bin"))
         (v10-bin (file-name-concat tmp "versions" "node" "v20.10.0" "bin")))
    (unwind-protect
        (progn
          (make-directory alias-dir t)
          (make-directory v9-bin t)
          (make-directory v10-bin t)
          (with-temp-file (file-name-concat alias-dir "default")
            (insert "20\n"))
          (let ((system-type 'gnu/linux)
                (process-environment (cons (concat "NVM_DIR=" tmp) process-environment)))
            (should (equal (dc-paths/find-nvm-bin-dir)
                           (file-name-as-directory v10-bin)))))
      (delete-directory tmp t))))

(ert-deftest dc-test/paths-maybe-reorder-exec-path ()
  "Moves Git/usr/bin and ~/bin to the front of `exec-path' without matching ~/bin-old."
  (let* ((home-fixed (dc-paths/normalize-path (getenv "HOME") t))
         (home-bin (concat home-fixed "/bin"))
         (home-bin-old (concat home-fixed "/bin-old"))
         (git-bin "c:/Program Files/Git/usr/bin")
         (exec-path (list "c:/Windows/System32" home-bin-old home-bin "c:/other" git-bin)))
    (dc-paths/maybe-reorder-exec-path-entries)
    (should (equal exec-path
                   (list home-bin git-bin "c:/Windows/System32" home-bin-old "c:/other")))))

(ert-deftest dc-test/paths-find-executable-in-paths ()
  "Returns full path for executable in search-paths, or nil when absent."
  (let* ((tmp (make-temp-file "dc-test-exec-" t))
         (bin (file-name-concat tmp "mytool.exe")))
    (unwind-protect
        (progn
          (with-temp-file bin (insert "stub"))
          (set-file-modes bin #o755)
          (should (equal (dc-paths/find-executable-in-paths "mytool.exe" (list tmp))
                         bin))
          (should-not (dc-paths/find-executable-in-paths "nonexistent.exe" (list tmp))))
      (delete-directory tmp t))))

;;; dc-edit tests

(ert-deftest dc-test/edit-fixup-linefeeds ()
  "Strips CR from entire buffer regardless of point position."
  (with-temp-buffer
    (insert "line1\r\nline2\r\nline3\r\n")
    (goto-char (point-max))
    (dc-edit/fixup-linefeeds)
    (should (equal (buffer-string) "line1\nline2\nline3\n"))))

(ert-deftest dc-test/edit-snake-to-camelcase ()
  "Converts snake_case word at point without overshooting into next word."
  (with-temp-buffer
    (insert "foo_bar_baz qux_quux")
    (goto-char (point-min))
    (dc-edit/snake-to-camelcase-word-at-point)
    (should (equal (buffer-string) "fooBarBaz qux_quux"))))

(ert-deftest dc-test/edit-snake-to-camelcase-on-whitespace ()
  "Does not error when point is not on a word."
  (with-temp-buffer
    (insert "   ")
    (goto-char (point-min))
    (dc-edit/snake-to-camelcase-word-at-point)
    (should (equal (buffer-string) "   "))))

(ert-deftest dc-test/edit-camel-to-snakecase ()
  "Converts camelCase word at point to snake_case."
  (with-temp-buffer
    (insert "fooBarBaz quxQuux")
    (goto-char (point-min))
    (dc-edit/camel-to-snakecase-word-at-point)
    (should (equal (buffer-string) "foo_bar_baz quxQuux"))))

(ert-deftest dc-test/edit-sort-words-in-region ()
  "Sorts words in region both case-sensitively and case-insensitively."
  (with-temp-buffer
    (insert "banana Apple cherry")
    (dc-edit/sort-words-in-region (point-min) (point-max) nil)
    (should (equal (buffer-string) "Apple banana cherry")))
  (with-temp-buffer
    (insert "banana apple Cherry")
    (dc-edit/sort-words-in-region (point-min) (point-max) t)
    (should (equal (buffer-string) "apple banana Cherry"))))

(ert-deftest dc-test/edit-sum-column ()
  "Sums positive and negative numbers in a rectangular region without switching buffer."
  (with-temp-buffer
    (let ((orig-buf (current-buffer)))
      (insert "a  10.50 x\nb  20.25 y\nc  -5.75 z\n")
      (dc-edit/sum-column 3 31)
      (should (eq (current-buffer) orig-buf))
      (should (equal (car kill-ring) (format "%f" 25.0))))))

(ert-deftest dc-test/edit-replace-filename ()
  "Replaces filenames at BOL, mid-line in quotes, 1-char basenames, and without displacing point."
  (let ((kill-ring nil))
    ;; At BOL
    (with-temp-buffer
      (let ((buffer-file-name "/tmp/NewWidget.java"))
        (insert "OldWidget.java // header")
        (goto-char (point-min))
        (dc-edit/replace-filename)
        (should (equal (buffer-string) "NewWidget.java // header"))))
    ;; Mid-line inside quotes (must not gobble include(")
    (with-temp-buffer
      (let ((buffer-file-name "/tmp/new.h"))
        (insert "include(\"old.h\")")
        (search-backward "old")
        (dc-edit/replace-filename)
        (should (equal (buffer-string) "include(\"new.h\")"))))
    ;; 1-char basename
    (with-temp-buffer
      (let ((buffer-file-name "/tmp/main.c"))
        (insert "a.c")
        (goto-char (point-min))
        (dc-edit/replace-filename)
        (should (equal (buffer-string) "main.c"))))
    ;; No filename under point: insert at point without jumping back
    (with-temp-buffer
      (let ((buffer-file-name "/tmp/app.el"))
        (insert "foo 123 ")
        (goto-char (point-max))
        (dc-edit/replace-filename)
        (should (equal (buffer-string) "foo 123 app.el"))))
    ;; Without extension
    (with-temp-buffer
      (let ((buffer-file-name "/tmp/NewClass.java"))
        (insert "public class OldClass {")
        (search-backward "OldClass")
        (dc-edit/replace-filename-no-extension)
        (should (equal (buffer-string) "public class NewClass {"))))))

(ert-deftest dc-test/edit-insert-uuid ()
  "Replaces UUID inside braces and preserves unrelated UUID earlier on the same line."
  (let ((kill-ring nil)
        (new-uuid "11111111-2222-3333-4444-555555555555")
        (old-uuid "550e8400-e29b-41d4-a716-446655440000"))
    (cl-letf (((symbol-function 'dc-edit/uuid-gen) (lambda () new-uuid)))
      ;; Inside braces (e.g. .csproj / .wixproj)
      (with-temp-buffer
        (insert (format "<ProjectGuid>{%s}</ProjectGuid>" old-uuid))
        (search-backward "e29b")
        (dc-edit/insert-uuid)
        (should (equal (buffer-string)
                       (format "<ProjectGuid>{%s}</ProjectGuid>" new-uuid))))
      ;; Unrelated UUID at BOL is preserved when point is at EOL
      (with-temp-buffer
        (insert (format "%s some text " old-uuid))
        (goto-char (point-max))
        (dc-edit/insert-uuid)
        (should (equal (buffer-string)
                       (format "%s some text %s" old-uuid new-uuid)))))))

(ert-deftest dc-test/edit-base64-encode-file ()
  "Encodes file contents using built-in base64."
  (let ((tmp-file (make-temp-file "dc-test-b64-")))
    (unwind-protect
        (progn
          (with-temp-file tmp-file
            (insert "hello world"))
          (should (equal (string-trim (dc-edit/base64-encode-file tmp-file))
                         "aGVsbG8gd29ybGQ=")))
      (delete-file tmp-file))))

(ert-deftest dc-test/edit-urlencode-urldecode-region ()
  "Round-trips URL encoding and decoding on a region."
  (with-temp-buffer
    (insert "a b&c=d")
    (dc-edit/urlencode-region (point-min) (point-max))
    (should (equal (buffer-string) "a%20b%26c%3Dd"))
    (dc-edit/urldecode-region (point-min) (point-max))
    (should (equal (buffer-string) "a b&c=d"))))

(ert-deftest dc-test/edit-get-value-from-comments ()
  "Extracts comment marker values with positive, negative, and 0 line limits."
  (with-temp-buffer
    (insert ";; Version: 1.2.3\n;; foo\n;; bar\n;; baz\n;; Key+1: trailing-val\n")
    (should (equal (dc-edit/get-value-from-comments "Version" 2) "1.2.3"))
    (should-not (dc-edit/get-value-from-comments "Key+1" 2))
    (should (equal (dc-edit/get-value-from-comments "Key+1" -2) "trailing-val"))
    (should (equal (dc-edit/get-value-from-comments "Key+1" 0) "trailing-val"))))

;;; dc-utils tests

(ert-deftest dc-test/utils-cleanup-stale-elpa-packages ()
  "Keeps highest version directory, ignores regular files, and respects dry-run."
  (let ((tmp (make-temp-file "dc-test-elpa-" t)))
    (unwind-protect
        (let ((old-dir (file-name-concat tmp "foo-20250101.100"))
              (new-dir (file-name-concat tmp "foo-20260101.200"))
              (plain-file (file-name-concat tmp "foo-20240101.100")))
          (make-directory old-dir)
          (make-directory new-dir)
          (with-temp-file plain-file (insert "not a dir"))
          (dc-utils/cleanup-stale-elpa-packages tmp t)
          (should (file-directory-p old-dir))
          (should (file-directory-p new-dir))
          (dc-utils/cleanup-stale-elpa-packages tmp nil)
          (should-not (file-exists-p old-dir))
          (should (file-directory-p new-dir))
          (should (file-exists-p plain-file)))
      (delete-directory tmp t))))

(ert-deftest dc-test/utils-find-file-with-line-number ()
  "Parses file:line:col and leaves plain/Windows paths untouched."
  (let ((captured-path nil))
    (with-temp-buffer
      (insert "line1\nline2\n1234567890\n")
      (let* ((buf (current-buffer))
             (fake-find (lambda (p &rest _rest)
                          (setq captured-path p)
                          buf)))
        (dc-utils--find-file-with-line-number fake-find "c:/foo/bar.js:3:5")
        (should (equal captured-path "c:/foo/bar.js"))
        (should (= (line-number-at-pos) 3))
        (should (= (current-column) 4))
        ;; Out-of-range column clamps to end of target line
        (dc-utils--find-file-with-line-number fake-find "c:/foo/bar.js:2:999")
        (should (= (line-number-at-pos) 2))
        (should (= (current-column) 5))
        (dc-utils--find-file-with-line-number fake-find "c:/foo/bar.el")
        (should (equal captured-path "c:/foo/bar.el"))))))

;;; dc-gemini tests

(ert-deftest dc-test/gemini-parse-properties-file-cache ()
  "Parses key: value properties, skips comments, handles missing files, and caches by mtime."
  (let ((tmp-file (make-temp-file "dc-test-gemini-props-"))
        (dc-gemini--properties-cache nil)
        (dc-gemini--properties-file-mtime nil))
    (unwind-protect
        (let ((dc-gemini-properties-file tmp-file))
          (with-temp-file tmp-file
            (insert "# comment\n\nApiKey: secret-123\nModel: gemini-2.5-pro\n"))
          (should (equal (dc-gemini--read-property-value-from-cache "apikey") "secret-123"))
          (should (equal (dc-gemini--read-property-value-from-cache "MODEL") "gemini-2.5-pro"))
          (should-not (dc-gemini--read-property-value-from-cache "missing"))
          (delete-file tmp-file)
          (should-not (dc-gemini--read-property-value-from-cache "apikey")))
      (when (file-exists-p tmp-file)
        (delete-file tmp-file)))))

(ert-deftest dc-test/gemini-fill-paragraphs-intelligently ()
  "Handles trailing blank lines, code blocks at EOF, and bullets without double-spacing."
  (with-temp-buffer
    (let ((fill-column 40))
      (insert "- first bullet\n- second bullet\n\n```python\nvery_long_code_line = 'should not be wrapped at all by fill'\n```\n   ")
      (dc-gemini--fill-paragraphs-intelligently)
      (should (string-match-p "^- first bullet\n- second bullet\n" (buffer-string)))
      (should (string-match-p "very_long_code_line = 'should not be wrapped at all by fill'" (buffer-string))))))

(ert-deftest dc-test/gemini-current-generative-model-p ()
  "Accepts active generateContent models and rejects deprecated or non-generative ones."
  (let ((good (make-hash-table :test 'equal))
        (old (make-hash-table :test 'equal))
        (embed (make-hash-table :test 'equal)))
    (puthash "description" "Current Gemini model" good)
    (puthash "supportedGenerationMethods" '("generateContent") good)
    (puthash "description" "Deprecated legacy model" old)
    (puthash "supportedGenerationMethods" '("generateContent") old)
    (puthash "description" "Embedding model" embed)
    (puthash "supportedGenerationMethods" '("embedContent") embed)
    (let ((case-fold-search nil))
      (should (dc-gemini--current-generative-model-p good))
      (should-not (dc-gemini--current-generative-model-p old))
      (should-not (dc-gemini--current-generative-model-p embed)))))

;;; dc-cloud tests

(ert-deftest dc-test/cloud-pkce-s256-code-challenge ()
  "Matches the RFC 7636 Appendix B S256 test vector."
  (should (equal (dc-cloud/pkce-s256-code-challenge
                  "dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk")
                 "E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM")))

(ert-deftest dc-test/cloud-googleapis-project-id ()
  "Extracts project_id from JSON keyfile and returns nil if file is absent."
  (let ((tmp-file (make-temp-file "dc-test-gcp-key-")))
    (unwind-protect
        (progn
          (with-temp-file tmp-file
            (insert "{\"type\":\"service_account\",\"project_id\":\"my-gcp-proj\"}"))
          (should (equal (dc-cloud/googleapis-project-id tmp-file) "my-gcp-proj"))
          (delete-file tmp-file)
          (should-not (dc-cloud/googleapis-project-id tmp-file)))
      (when (file-exists-p tmp-file)
        (delete-file tmp-file)))))

(ert-deftest dc-test/cloud-gcloud-auth-print-token-cache-and-crlf ()
  "Trims CRLF, caches valid tokens within TTL, and skips caching invalid output."
  (let ((dc-cloud--gcloud-token-cache (make-hash-table :test 'equal))
        (dc-cloud-gcloud-auth-cache-ttl 60)
        (calls 0)
        (fake-output "warning line\r\nya29.valid-token\r\n"))
    (cl-letf (((symbol-function 'shell-command-to-string)
               (lambda (_cmd)
                 (setq calls (1+ calls))
                 fake-output)))
      (should (equal (dc-cloud--gcloud-auth-print-token "access") "ya29.valid-token"))
      (should (= calls 1))
      ;; Cache hit
      (should (equal (dc-cloud--gcloud-auth-print-token "access") "ya29.valid-token"))
      (should (= calls 1))
      ;; Invalid output is not cached
      (setq fake-output "ERROR: not logged in\r\n")
      (should (equal (dc-cloud--gcloud-auth-print-token "identity") "ERROR: not logged in"))
      (should (= calls 2))
      (should (equal (dc-cloud--gcloud-auth-print-token "identity") "ERROR: not logged in"))
      (should (= calls 3)))))

(ert-deftest dc-test/cloud-buganizer-open ()
  "Parses b/12345, b12345, 12345, and punctuated forms into Buganizer URLs."
  (let ((opened nil))
    (cl-letf (((symbol-function 'browse-url)
               (lambda (url &rest _args) (setq opened url))))
      (dolist (case '(("b/12345" 1 "https://b.corp.google.com/issues/12345")
                      ("b/12345" 5 "https://b.corp.google.com/issues/12345")
                      ("(b/67890)," 3 "https://b.corp.google.com/issues/67890")
                      ("b54321" 1 "https://b.corp.google.com/issues/54321")
                      ("99999" 2 "https://b.corp.google.com/issues/99999")
                      ("banana" 1 nil)))
        (setq opened nil)
        (with-temp-buffer
          (insert (nth 0 case))
          (goto-char (nth 1 case))
          (dc-cloud/buganizer-open)
          (should (equal opened (nth 2 case))))))))

(ert-deftest dc-test/cloud-copy-value-from-key-into-killring ()
  "Extracts value with literal key matching and handles misses/missing buffer."
  (let ((kill-ring nil))
    (with-temp-buffer
      (insert "apiXkey   wrong-secret\n  api.key   real-secret\n")
      (let ((fake-buf (current-buffer)))
        (cl-letf (((symbol-function 'get-buffer)
                   (lambda (name) (when (equal name "pwds.txt.gpg") fake-buf))))
          (dc-cloud/copy-value-from-key-into-killring "api.key")
          (should (equal (car kill-ring) "real-secret"))
          (dc-cloud/copy-value-from-key-into-killring "nonexistent")
          (should (equal (car kill-ring) "--")))))
    (cl-letf (((symbol-function 'get-buffer) (lambda (_name) nil)))
      (dc-cloud/copy-value-from-key-into-killring "api.key")
      (should (equal (car kill-ring) "xx")))))

;;; dc-xml tests

(ert-deftest dc-test/xml-escape-unescape-html-and-xml ()
  "Round-trips HTML entities and unescapes XML entities."
  (with-temp-buffer
    (insert "<tag attr=\"a&b\">")
    (dc-xml/escape-html-in-region (point-min) (point-max))
    (should (equal (buffer-string) "&lt;tag attr=\"a&amp;b\"&gt;"))
    (dc-xml/unescape-html-in-region (point-min) (point-max))
    (should (equal (buffer-string) "<tag attr=\"a&b\">")))
  (with-temp-buffer
    (insert "&lt;a title=&quot;x&apos;s&quot;&gt;&amp;lt;&lt;/a&gt;")
    (dc-xml/unescape-xml-in-region (point-min) (point-max))
    (should (equal (buffer-string) "<a title=\"x's\">&lt;</a>"))))

(ert-deftest dc-test/xml-comment-region-nested ()
  "Comments and uncomments XML regions including tight nested comments and empty regions."
  (with-temp-buffer
    (insert "<root>\n  <!--inner-->\n</root>\n")
    (dc-xml/comment-region (point-min) (point-max))
    (should (string-match-p "^<!--\n" (buffer-string)))
    (should (string-match-p "< ! - -inner- - >" (buffer-string)))
    (dc-xml/comment-region (point-min) (point-max) '(4))
    (should (equal (buffer-string) "<root>\n  <!--inner-->\n</root>\n")))
  (with-temp-buffer
    (insert "<!-- <foo/> -->")
    (dc-xml/comment-region (point-min) (point-max) '(4))
    (should (equal (buffer-string) "<foo/>")))
  (with-temp-buffer
    (dc-xml/comment-region (point-min) (point-max))
    (should (equal (buffer-string) ""))))

(ert-deftest dc-test/xml-parse-tag-preserves-comments ()
  "`dc-xml/parse-region' retains XML comments without globally overriding `xml-parse-tag-1'."
  (should-not (eq (symbol-function 'xml-parse-tag-1) #'dc-xml--parse-tag-1))
  (with-temp-buffer
    (insert "<root><!-- keep me --><child/></root>")
    (let* ((tree (car (dc-xml/parse-region (point-min) (point-max))))
           (children (xml-node-children tree)))
      (should (equal (car children) '(nil . "<!-- keep me -->")))
      (should (eq (xml-node-name (cadr children)) 'child)))))

;;; dc-sane-sorting tests

(ert-deftest dc-test/ss-alphaexact-startswith-first ()
  "Places exact match first, then prefix matches alphabetically, then rest."
  (cl-letf (((symbol-function 'minibuffer-contents-no-properties)
             (lambda () "grep")))
    (should (equal (dc-ss/alphaexact-startswith-first
                    '("rgrep" "grep-find" "grep" "lgrep" "grep-mode"))
                   '("grep" "grep-find" "grep-mode" "lgrep" "rgrep")))
    (let ((completion-ignore-case t))
      (should (equal (dc-ss/alphaexact-startswith-first
                      '("rgrep" "Grep-find" "GREP" "lgrep"))
                     '("GREP" "Grep-find" "lgrep" "rgrep"))))))

(ert-deftest dc-test/ss-files-sorting ()
  "Places exact match first, sorts ignoring trailing slash, and puts ./ last."
  (cl-letf (((symbol-function 'minibuffer-contents-no-properties)
             (lambda () "~/dir/foo")))
    (should (equal (dc-ss/files '("./" "foo-bar/" "bar" "foo" "foo/"))
                   '("foo" "bar" "foo/" "foo-bar/" "./"))))
  ;; Does not falsely promote suffix matches like "auto-insert-plus.el" over "el/"
  (cl-letf (((symbol-function 'minibuffer-contents-no-properties)
             (lambda () "~/elisp/el")))
    (should (equal (dc-ss/files '("auto-insert-plus.el" "bar.el" "el/" "elisp.el"))
                   '("el/" "auto-insert-plus.el" "bar.el" "elisp.el")))))

(ert-deftest dc-test/ss-completion-fn ()
  "Returns category metadata for supported categories and errors otherwise."
  (let ((fn (dc-ss/completion-fn '("b" "a") 'sorted-sanely)))
    (should (equal (funcall fn "" nil 'metadata)
                   '(metadata (category . sorted-sanely)))))
  (should-error (dc-ss/completion-fn '("a") 'not-a-category)))

;;; dc-python-extensions tests

(ert-deftest dc-test/pe-has-pep723-p ()
  "Detects PEP 723 script block within first 2048 chars and ignores absent/late blocks."
  (with-temp-buffer
    (insert "#!/usr/bin/env python3\n# /// script\n# dependencies = []\n# ///\n")
    (should (dc-pe/has-pep723-p)))
  (with-temp-buffer
    (insert "print('hello')\n")
    (should-not (dc-pe/has-pep723-p)))
  (with-temp-buffer
    (insert (make-string 2100 ?\n) "# /// script\n")
    (should-not (dc-pe/has-pep723-p))))

(ert-deftest dc-test/pe-refactor-multiline-imports ()
  "Splits multiline and multi-symbol imports while leaving single imports alone."
  (with-temp-buffer
    (python-mode)
    (insert "from os import (\n    path,  # comment\n    environ as env,\n)\n"
            "from sys import argv, exit\n"
            "from json import loads\n")
    (dc-pe/refactor-multiline-imports)
    (should (equal (buffer-string)
                   (concat "from os import path\n"
                           "from os import environ as env\n"
                           "from sys import argv\n"
                           "from sys import exit\n"
                           "from json import loads\n")))))

(ert-deftest dc-test/pe-extract-python-imports ()
  "Extracts single-line and parenthesized multiline Python imports."
  (with-temp-buffer
    (python-mode)
    (insert "import os\n"
            "x = 1\n"
            "from typing import (\n    List,\n    Dict,\n)\n")
    (should (equal (dc-pe/extract-python-imports)
                   "import os\nfrom typing import (\n    List,\n    Dict,\n)"))))

(ert-deftest dc-test/pe-tool-label-and-prefer-tool ()
  "Formats prompt labels and promotes preferred tool to the front."
  (should (equal (dc-pe--tool-label ?i "pyink") "py[i]nk"))
  (should (equal (dc-pe--tool-label ?x "ruff") "[x]ruff"))
  (should (equal (dc-pe--prefer-tool '((?g . "gpylint") (?l . "pylint") (?r . "ruff")) 'pylint)
                 '((?l . "pylint") (?g . "gpylint") (?r . "ruff")))))

(ert-deftest dc-test/pe-infer-dependencies ()
  "Parses both empty [] and populated dependency lists from Gemini output."
  (with-temp-buffer
    (python-mode)
    (insert "import os\n")
    (cl-letf (((symbol-function 'dc-gemini/generate-content)
               (lambda (_prompt) "Here you go:\n[]\n")))
      (should (equal (dc-pe/infer-dependencies) "[]")))
    (cl-letf (((symbol-function 'dc-gemini/generate-content)
               (lambda (_prompt) "  [ \"requests\", \"pyyaml\" ]")))
      (should (equal (dc-pe/infer-dependencies) "[ \"requests\", \"pyyaml\" ]")))))

(ert-deftest dc-test/pe-basedpyright-compilation-regexp ()
  "Matches both Windows drive-letter and POSIX paths in basedpyright output."
  (require 'compile)
  (cl-letf (((symbol-function 'dc-pe--find-basedpyright) (lambda () "/usr/bin/basedpyright")))
    (with-temp-buffer
      (dc-pe/basedpyright-check-command)))
  (let ((re (cadr (assq 'basedpyright compilation-error-regexp-alist-alist))))
    (should re)
    (should (string-match re "  /usr/local/src/app.py:42:7 - error: bad type"))
    (should (equal (match-string 1 "  /usr/local/src/app.py:42:7 - error: bad type")
                   "/usr/local/src/app.py"))
    (should (string-match re "  C:\\proj\\app.py:10:3 - error: bad type"))
    (should (equal (match-string 1 "  C:\\proj\\app.py:10:3 - error: bad type")
                   "C:\\proj\\app.py"))))

(ert-deftest dc-test/pe-select-tools-reinvoke ()
  "Re-running `dc-pe/select-tools' replaces the prior Flymake backend rather than stacking."
  (with-temp-buffer
    (setq-local flymake-diagnostic-functions nil)
    (setq-local dc-pe-linter 'gpylint)
    (dc-pe/select-tools)
    (should (memq 'dc-pe/flymake-gpylint flymake-diagnostic-functions))
    (setq-local dc-pe-linter 'pylint)
    (dc-pe/select-tools)
    (should (memq 'dc-pe/flymake-pylint flymake-diagnostic-functions))
    (should-not (memq 'dc-pe/flymake-gpylint flymake-diagnostic-functions))))

;;; elisp-fix-indent tests

(ert-deftest dc-test/efi-quoted-plist-and-use-package-vc ()
  "Indents quoted plists and keyword lists cleanly while preserving normal Elisp."
  (with-temp-buffer
    (emacs-lisp-mode)
    (setq-local indent-tabs-mode nil)
    (setq-local lisp-indent-function #'efi/lisp-indent-function)
    (insert "(setq x '(:a 1\n:b 2\n:c 3))\n\n"
            "(use-package foo\n:vc (:url \"https://example.com\"\n:rev :newest))\n\n"
            "(defun bar (a b)\n(if a\nb\nnil))\n")
    (indent-region (point-min) (point-max))
    (should (equal (buffer-string)
                   (concat "(setq x '(:a 1\n"
                           "          :b 2\n"
                           "          :c 3))\n\n"
                           "(use-package foo\n"
                           "  :vc (:url \"https://example.com\"\n"
                           "       :rev :newest))\n\n"
                           "(defun bar (a b)\n"
                           "  (if a\n"
                           "      b\n"
                           "    nil))\n")))))

;;; dc-timestamp tests

(ert-deftest dc-test/ts-parsers-and-invalid-month ()
  "Parsers round-trip current time within 10s and return nil on invalid months."
  (dolist (entry dc-ts--time-formats)
    (let* ((fmt (nth 0 entry))
           (regex (nth 1 entry))
           (parser (nth 2 entry))
           (formatted (format-time-string fmt))
           (parsed (funcall parser formatted regex)))
      (should parsed)
      (should (dc-ts--time-is-within-seconds parsed 10))))
  (let ((ybe (nth 2 dc-ts--time-formats))
        (rfc (nth 1 dc-ts--time-formats)))
    (should-not (funcall (nth 2 ybe) "2025 NotAMonth 12" (nth 1 ybe)))
    (should-not (funcall (nth 2 rfc) "Monday, 12 NotAMonth 2025, 10:00" (nth 1 rfc)))))

(ert-deftest dc-test/ts-time-is-within-seconds ()
  "Accepts timestamps within +/- delta and rejects old or future timestamps."
  (let ((now (current-time)))
    (should (dc-ts--time-is-within-seconds now 10))
    (should-not (dc-ts--time-is-within-seconds (time-subtract now 60) 10))
    (should-not (dc-ts--time-is-within-seconds (time-add now 60) 10))))

(ert-deftest dc-test/ts-insert-timeofday-cycling ()
  "Cycles formats on repeated calls and updates old timestamps in the same format."
  (with-temp-buffer
    (dc-ts/insert-timeofday)
    (let ((first (buffer-string)))
      (should (string-match-p (nth 1 (nth 0 dc-ts--time-formats)) first))
      (dc-ts/insert-timeofday)
      (should (string-match-p (nth 1 (nth 1 dc-ts--time-formats)) (buffer-string)))))
  (with-temp-buffer
    (insert "20130820-0848")
    (goto-char (point-min))
    (dc-ts/insert-timeofday)
    (should (string-match-p (nth 1 (nth 0 dc-ts--time-formats)) (buffer-string)))
    (should-not (equal (buffer-string) "20130820-0848"))))

(ert-deftest dc-test/ts-insert-timeofday-point-placement-and-validation ()
  "Preserves unrelated timestamps on the same line, handles mid-timestamp point, and ignores invalid months."
  ;; Point at EOL after an earlier timestamp does not delete the earlier timestamp
  (with-temp-buffer
    (insert "20130820-0848 some note ")
    (goto-char (point-max))
    (dc-ts/insert-timeofday)
    (should (string-prefix-p "20130820-0848 some note " (buffer-string)))
    (should (string-match-p (concat "^20130820-0848 some note "
                                    (nth 1 (nth 0 dc-ts--time-formats)) "$")
                            (buffer-string))))
  ;; Point in the middle of a multi-word timestamp after a comment prefix updates in place
  (with-temp-buffer
    (insert "// Tuesday, 20 August 2013, 08:48")
    (search-backward "August")
    (dc-ts/insert-timeofday)
    (should (string-match-p (concat "^// " (nth 1 (nth 1 dc-ts--time-formats)) "$")
                            (buffer-string))))
  ;; Point on the HH:MM:SS portion of an ISO 8601 timestamp replaces the whole ISO timestamp
  (with-temp-buffer
    (insert "2013-08-20T08:48:00")
    (search-backward "48")
    (dc-ts/insert-timeofday)
    (should (string-match-p (concat "^" (nth 1 (nth 4 dc-ts--time-formats)) "$")
                            (buffer-string))))
  ;; Non-month text like "2026 Foo 12" is not deleted
  (with-temp-buffer
    (insert "2026 Foo 12")
    (goto-char (point-min))
    (dc-ts/insert-timeofday)
    (should (string-suffix-p "2026 Foo 12" (buffer-string)))))

(ert-deftest dc-test/ts-insert-currentTimeMillis ()
  "Inserts a numeric Unix epoch millisecond timestamp."
  (with-temp-buffer
    (dc-ts/insert-currentTimeMillis)
    (should (string-match-p "\\`[0-9]\\{13,\\}\\'" (buffer-string)))))

;;; dino-prettierd-cleanup tests

(ert-deftest dc-test/prettierd-is-process-p ()
  "Matches node prettierd daemon processes (including quoted paths) and rejects others."
  (should (dino/is-prettierd-process-p
           '((args . "/usr/bin/node /opt/prettierd/daemon.js"))))
  (should (dino/is-prettierd-process-p
           '((args . "\"C:\\nvm4w\\nodejs\\node.exe\" C:\\nvm4w\\prettierd\\daemon.js"))))
  (should-not (dino/is-prettierd-process-p
               '((args . "/usr/bin/node /opt/other/server.js"))))
  (should-not (dino/is-prettierd-process-p
               '((args . "/usr/bin/python prettierd/daemon.js"))))
  (should-not (dino/is-prettierd-process-p '((args . nil)))))

(ert-deftest dc-test/prettierd-kill-pids ()
  "Dry-run skips signaling; real run counts only successful signal-process calls."
  (let (signaled messages)
    (cl-letf (((symbol-function 'signal-process)
               (lambda (pid _sig)
                 (push pid signaled)
                 (if (= pid 101) 0 -1)))
              ((symbol-function 'message)
               (lambda (fmt &rest args)
                 (push (apply #'format fmt args) messages))))
      (dino/prettierd--kill-pids '(101 102) nil t nil)
      (should-not signaled)
      (should (equal (car messages) "Would have cleaned up 2 prettierd processes."))
      (setq messages nil)
      (dino/prettierd--kill-pids '(101 102) nil nil nil)
      (should (equal (nreverse signaled) '(101 102)))
      (should (equal (car messages) "Cleaned up 1 prettierd process.")))))

(ert-deftest dc-test/prettierd-timer-lifecycle ()
  "Start creates a timer idempotently; stop cancels and clears it."
  (let ((dino/prettierd-cleanup-timer nil))
    (unwind-protect
        (let ((t1 (dino/prettierd-start-cleanup-timer)))
          (should (timerp t1))
          (should (eq (dino/prettierd-start-cleanup-timer) t1))
          (dino/prettierd-stop-cleanup-timer)
          (should-not dino/prettierd-cleanup-timer))
      (dino/prettierd-stop-cleanup-timer))))

;;; dc-dired tests

(ert-deftest dc-test/dired-to-scp-arg ()
  "Converts TRAMP paths to user@host:path and expands local paths."
  (should (equal (dc-dired--to-scp-arg "/scp:cloudtop:/tmp/foo.txt")
                 "cloudtop:/tmp/foo.txt"))
  (should (equal (dc-dired--to-scp-arg "/scp:alice@cloudtop:/tmp/foo.txt")
                 "alice@cloudtop:/tmp/foo.txt"))
  (should (equal (dc-dired--to-scp-arg "/tmp/local.txt")
                 (expand-file-name "/tmp/local.txt"))))

(ert-deftest dc-test/dired-sorting-switches ()
  "Rotates sort switches and generates collapsed switch strings."
  (let ((dc-dired-sort-switches-to-cycle '("t" "U" "S" "")))
    (should (equal (dc-dired--next-sorting-switch "t") "U"))
    (should (equal (dc-dired--next-sorting-switch "S") ""))
    (should (equal (dc-dired--next-sorting-switch "") "t"))
    (should (equal (dc-dired--generate-new-sorting-switch-string "S" "-lat") "-laS"))
    (should (equal (dc-dired--generate-new-sorting-switch-string "U" "-laht") "-lahU"))))

(ert-deftest dc-test/dired-sort-set-modeline ()
  "Sets mode-name accurately for all five sort modes."
  (with-temp-buffer
    (dired-mode)
    (dolist (pair '(("-lat" . "Dired/mtime")
                    ("-laU" . "Dired/ctime")
                    ("-laX" . "Dired/ext")
                    ("-laS" . "Dired/sz")
                    ("-la"  . "Dired/name")))
      (dc-dired--sort-set-modeline (car pair))
      (should (equal mode-name (cdr pair))))))

(ert-deftest dc-test/dired-format-file-size ()
  "Formats small, multi-gigabyte, and huge file sizes cleanly."
  (should (equal (string-trim (ls-lisp-format-file-size 512 t)) "512"))
  (should (equal (string-trim (ls-lisp-format-file-size (* 20 1024 1024 1024.0) t)) "20G"))
  (should (equal (string-trim (ls-lisp-format-file-size 123456789012.0 nil)) "123456789012"))
  (should (string-suffix-p "E" (string-trim (ls-lisp-format-file-size 1e24 t)))))

;;; auto-insert-plus tests

(ert-deftest dc-test/aip-expand-expandos-core ()
  "Expands filename, env, escape, and @DOT@ expandos and leaves literal @ alone."
  (let ((process-environment (cons "AIP_TEST_VAR=hello" process-environment)))
    (with-temp-buffer
      (let ((buffer-file-name "/tmp/project/widget.py"))
        (insert "F:@FILENAME@|B:@BASEFILENAME@|S:@BASEFILENAMELESSEXTENSION@|"
                "E1:@ENV(AIP_TEST_VAR)@|E2:@ENV(AIP_UNSET_VAR_XYZ)@|"
                "A:@@|N:@NIL@|M:user@example.com|@DOT@end")
        (aip/expand-expandos)
        (should (equal (buffer-string)
                       (concat "F:/tmp/project/widget.py|B:widget.py|S:widget|"
                               "E1:hello|E2:AIP_UNSET_VAR_XYZ|"
                               "A:@|N:|M:user@example.com|end")))
        (should (looking-at "end"))))))

(ert-deftest dc-test/aip-expand-expandos-edge-cases ()
  "Handles nil buffer-file-name, non-string/empty @LISP@, case-fold, and empty alist."
  (with-temp-buffer
    (let ((buffer-file-name nil)
          (case-fold-search t))
      (insert "F:@FILENAME@|B:@BASEFILENAME@|S:@BASEFILENAMELESSEXTENSION@|"
              "L1:@LISP(\"ok\")@|L2:@LISP(nil)@|L3:@LISP((+ 1 2))@|L4:@LISP()@|"
              "C:@date@")
      (aip/expand-expandos)
      (should (equal (buffer-string) "F:|B:|S:|L1:ok|L2:|L3:3|L4:|C:@date@"))))
  (let ((aip/expandos-alist nil))
    (with-temp-buffer
      (insert "hello @DATE@ world")
      (aip/expand-expandos)
      (should (equal (buffer-string) "hello @DATE@ world")))))

(ert-deftest dc-test/aip-expand-insert-file ()
  "Resolves @INSERT@ relative to `auto-insert-directory' and reports missing files."
  (let ((tmp (make-temp-file "dc-test-aip-insert-" t)))
    (unwind-protect
        (let ((auto-insert-directory tmp)
              (default-directory temporary-file-directory))
          (with-temp-file (file-name-concat tmp "Header.txt")
            (insert "Escaped: @@"))
          (with-temp-buffer
            (insert "@INSERT(Header.txt)@|@INSERTFILE(NoSuchFile.txt)@")
            (aip/expand-expandos)
            (should (equal (buffer-string)
                           "Escaped: @|The file 'NoSuchFile.txt' is not readable"))))
      (delete-directory tmp t))))

(ert-deftest dc-test/aip-configure-templates ()
  "Discovers Template.<ext>, skips multi-dot/other files, and honors precedence."
  (let ((tmp (make-temp-file "dc-test-aip-cfg-" t)))
    (unwind-protect
        (progn
          (with-temp-file (file-name-concat tmp "Template.py") (insert ""))
          (with-temp-file (file-name-concat tmp "Template.js") (insert ""))
          (with-temp-file (file-name-concat tmp "Template.old.htm") (insert ""))
          (with-temp-file (file-name-concat tmp "Copyright.txt") (insert ""))
          (let ((auto-insert-directory tmp)
                (auto-insert-alist nil)
                (aip/--extra-alist nil))
            (aip/configure-templates '(("\\.py\\'" . "Custom.py")
                                       ("[Mm]akefile\\'" . "Template.makefile")))
            (should (equal (assoc "\\.py\\'" auto-insert-alist)
                           '("\\.py\\'" . ["Custom.py" aip/expand-expandos])))
            (should (equal (assoc "\\.js\\'" auto-insert-alist)
                           '("\\.js\\'" . ["Template.js" aip/expand-expandos])))
            (should (equal (assoc "[Mm]akefile\\'" auto-insert-alist)
                           '("[Mm]akefile\\'" . ["Template.makefile" aip/expand-expandos])))
            (should-not (assoc "\\.old\\.htm\\'" auto-insert-alist))
            (should (= (length auto-insert-alist) 3))
            ;; explicit-only skips directory scan
            (aip/configure-templates '(("\\.py\\'" . "Custom.py")) t)
            (should (equal auto-insert-alist
                           '(("\\.py\\'" . ["Custom.py" aip/expand-expandos]))))))
      (delete-directory tmp t))))

;;; dc-g3 tests

(ert-deftest dc-test/g3-normalize-subpath ()
  "Normalizes relative and google3 paths, collapses .., and rejects invalid inputs."
  (should (equal (dc-g3--normalize-subpath "edge/prism") "edge/prism/"))
  (should (equal (dc-g3--normalize-subpath "  /google/src/files/head/depot/google3/edge/prism/  ")
                 "edge/prism/"))
  (should (equal (dc-g3--normalize-subpath "/google/src/cloud/dchiesa/ws/google3/edge/prism/..")
                 "edge/"))
  (should-error (dc-g3--normalize-subpath "/google/src/cloud/dchiesa/ws/google3/")
                :type 'user-error)
  (should-error (dc-g3--normalize-subpath "/tmp/not-google3")
                :type 'user-error)
  (should-error (dc-g3--normalize-subpath nil)
                :type 'user-error))

(ert-deftest dc-test/g3-current-citc-workspace ()
  "Extracts workspace name with or without trailing slash and returns nil outside CitC."
  (let ((dc-g3-cloud-dir "/google/src/cloud/dchiesa"))
    (let ((default-directory "/google/src/cloud/dchiesa/my-ws/google3/edge/"))
      (should (equal (dc-g3--current-citc-workspace) "my-ws")))
    (let ((default-directory "/google/src/cloud/dchiesa/my-ws"))
      (should (equal (dc-g3--current-citc-workspace) "my-ws")))
    (let ((default-directory "/tmp/other/"))
      (should-not (dc-g3--current-citc-workspace)))))

(ert-deftest dc-test/g3-get-workspaces ()
  "Returns sorted workspace directories excluding .citc and regular files."
  (let ((tmp (make-temp-file "dc-test-g3-ws-" t)))
    (unwind-protect
        (progn
          (make-directory (file-name-concat tmp "ws-b"))
          (make-directory (file-name-concat tmp "ws-a"))
          (make-directory (file-name-concat tmp ".citc"))
          (with-temp-file (file-name-concat tmp "plain-file") (insert ""))
          (should (equal (dc-g3--get-workspaces tmp) '("ws-a" "ws-b")))
          (should-not (dc-g3--get-workspaces (file-name-concat tmp "missing"))))
      (delete-directory tmp t))))

(ert-deftest dc-test/g3-favorites-persistence ()
  "Adds, persists, reloads, and removes favorites cleanly."
  (let ((tmp (make-temp-file "dc-test-g3-favs-" t)))
    (unwind-protect
        (let ((dc-g3-favorites-file (file-name-concat tmp "g3-favorites.el"))
              (dc-g3-default-favorites '("edge/prism/"))
              (dc-g3--favorites 'unset))
          (should (equal (dc-g3--load-favorites) '("edge/prism/")))
          (dc-g3/add-favorite "/google/src/files/head/depot/google3/foo/bar")
          (should (equal dc-g3--favorites '("edge/prism/" "foo/bar/")))
          ;; Reload from disk
          (setq dc-g3--favorites 'unset)
          (should (equal (dc-g3--load-favorites) '("edge/prism/" "foo/bar/")))
          ;; Remove and reload
          (dc-g3/remove-favorite "foo/bar/")
          (setq dc-g3--favorites 'unset)
          (should (equal (dc-g3--load-favorites) '("edge/prism/"))))
      (delete-directory tmp t))))

;;; dc-magit-gerrit tests

(ert-deftest dc-test/mg-extract-change-num ()
  "Extracts numeric Gerrit change IDs from numbers, refs, branch names, and URLs."
  (should (equal (dc-mg--extract-change-num 641358) "641358"))
  (should (equal (dc-mg--extract-change-num "  641358  ") "641358"))
  (should (equal (dc-mg--extract-change-num "refs/changes/58/641358/17") "641358"))
  (should (equal (dc-mg--extract-change-num "change-641358") "641358"))
  (should (equal (dc-mg--extract-change-num "review/641358") "641358"))
  (should (equal (dc-mg--extract-change-num "https://example.git.corp.google.com/c/repo/+/641358/3")
                 "641358"))
  (should-error (dc-mg--extract-change-num "not-a-change") :type 'user-error)
  (should-error (dc-mg--extract-change-num nil) :type 'user-error))

;;; salted tests

(ert-deftest dc-test/salted-utility-path ()
  "Signals user-error when salted--salt-file-utility is nil or missing."
  (let ((salted--salt-file-utility nil))
    (should-error (salted--utility-path) :type 'user-error))
  (let ((salted--salt-file-utility "/nonexistent/path/to/salt_file"))
    (should-error (salted--utility-path) :type 'user-error)))

(ert-deftest dc-test/salted-write-contents-preserves-buffer ()
  "Encrypts to disk without mutating live buffer text or mixing stderr."
  (let ((tmp (make-temp-file "dc-test-salted-" nil ".salted")))
    (unwind-protect
        (with-temp-buffer
          (setq buffer-file-name tmp)
          (setq-local salted--salt-file-passphrase "secret")
          (insert "café — secret text\n")
          (cl-letf (((symbol-function 'salted--utility-path)
                     (lambda () "/fake/salt_file"))
                    ((symbol-function 'call-process-region)
                     (lambda (_start _end _prog _del dest _disp &rest _args)
                       (let ((out-buf (car dest))
                             (err-file (cadr dest)))
                         (with-current-buffer out-buf
                           (insert "CIPHERTEXT"))
                         (with-temp-file err-file
                           (insert "harmless stderr warning\n"))
                         0))))
            (should (eq (salted--write-contents) t))
            (should (equal (buffer-string) "café — secret text\n"))
            (should-not (buffer-modified-p))
            (with-temp-buffer
              (insert-file-contents-literally tmp)
              (should (equal (buffer-string) "CIPHERTEXT")))))
      (when (file-exists-p tmp)
        (delete-file tmp)))))

(ert-deftest dc-test/salted-new-empty-file-mode ()
  "Entering salted-file-mode on an empty buffer skips decrypt and installs hook."
  (with-temp-buffer
    (let ((decrypt-called nil))
      (cl-letf (((symbol-function 'read-passwd) (lambda (&rest _) "pw"))
                ((symbol-function 'salted-decrypt-buffer)
                 (lambda (&rest _) (setq decrypt-called t))))
        (salted-file-mode)
        (should-not decrypt-called)
        (should (equal salted--salt-file-passphrase "pw"))
        (should backup-inhibited)
        (should (memq #'salted--write-contents write-contents-functions))))))

;;; restclient tests

(ert-deftest dc-test/restclient-var-eval ()
  "Evaluates := variable expressions referencing earlier vars via restclient-var."
  (with-temp-buffer
    (insert ":user = alice\n"
            ":pwd = s3cr3t\n"
            ":auth := (concat (restclient-var \":user\") \":\" (restclient-var \":pwd\"))\n"
            "GET https://example.com\n")
    (goto-char (point-max))
    (let ((vars (restclient--find-vars-before-point)))
      (should (equal (cdr (assoc ":auth" vars)) "alice:s3cr3t")))))

(ert-deftest dc-test/restclient-extract-helpers ()
  "Finds # rc-extract lines after a request and strips surrounding quotes."
  (should (equal (restclient--strip-surrounding-quotes "\"abc\"") "abc"))
  (should (equal (restclient--strip-surrounding-quotes "abc") "abc"))
  (with-temp-buffer
    (insert "GET https://example.com/items\n\n"
            "# rc-extract :id = $(jq -r .id)\n"
            "#\n"
            "# rc-extract :name = $(jq .name)\n"
            "# stop comment\n"
            "# rc-extract :ignored = $(jq .x)\n")
    (goto-char (point-min))
    (should (equal (restclient--find-extract-commands)
                   '((":id" "jq -r .id")
                     (":name" "jq .name"))))))

(ert-deftest dc-test/restclient-shell-quote-single ()
  "Safely single-quotes strings containing apostrophes for curl."
  (should (equal (restclient--shell-quote-single "it's ok") "'it'\\''s ok'"))
  (should (equal (restclient--shell-quote-single "plain") "'plain'")))

(ert-deftest dc-test/restclient-decode-response-headers-only ()
  "Ignores Content-Type mentions inside response body and handles lowercase headers."
  (let ((raw-buf (generate-new-buffer " *rc-raw-test*"))
        decoded-buf)
    (unwind-protect
        (progn
          (with-current-buffer raw-buf
            (insert "HTTP/1.1 200 OK\n"
                    "content-type: application/json; charset=utf-8\n\n"
                    "{\"note\": \"Content-Type: image/png\"}\n"))
          (setq decoded-buf (restclient--decode-response raw-buf " *rc-dec-test*" t))
          (with-current-buffer decoded-buf
            (should (eq buffer-file-coding-system 'utf-8))
            (should (string-match-p "image/png" (buffer-string)))))
      (when (buffer-live-p raw-buf) (kill-buffer raw-buf))
      (when (buffer-live-p decoded-buf) (kill-buffer decoded-buf)))))

(ert-deftest dc-test/restclient-parse-request-at-point ()
  "Parses method, headers, vars, compact JSON, and # rc-extract in one pass."
  (with-temp-buffer
    (insert ":host = https://api.example.com\n"
            ":-compact-json = true\n"
            "#\n"
            "POST :host/items\n"
            "Content-Type: application/json\n\n"
            "{\n  \"a\": 1,\n  \"b\": 2\n}\n"
            "# rc-extract :id = $(jq -r .id)\n")
    (goto-char (point-min))
    (search-forward "POST")
    (let ((req (restclient--parse-request-at-point)))
      (should (equal (plist-get req :method) "POST"))
      (should (equal (plist-get req :url) "https://api.example.com/items"))
      (should (equal (plist-get req :headers)
                     '(("Content-Type" . "application/json"))))
      (should (equal (plist-get req :entity) "{\"a\":1,\"b\":2}"))
      (should (equal (plist-get req :extracts) '((":id" "jq -r .id")))))))

(ert-deftest dc-test/restclient-compact-json-edge-cases ()
  "Preserves empty JSON objects {} and does not crash on empty bodies."
  (with-temp-buffer
    (insert ":-compact-json = true\n"
            "#\n"
            "POST https://api.example.com/a\n"
            "Content-Type: application/json\n\n"
            "{\n  \"filter\": {}\n}\n"
            "#\n"
            "GET https://api.example.com/b\n"
            "Content-Type: application/json\n"
            "#note: not a header\n")
    (goto-char (point-min))
    (search-forward "POST")
    (let ((req (restclient--parse-request-at-point)))
      (should (equal (plist-get req :entity) "{\"filter\":{}}")))
    (search-forward "GET")
    (let ((req (restclient--parse-request-at-point)))
      (should (equal (plist-get req :entity) ""))
      (should (equal (plist-get req :headers)
                     '(("Content-Type" . "application/json")))))))

(ert-deftest dc-test/restclient-prettify-json-unicode-safe ()
  "Decodes normal \\uXXXX escapes while preserving surrogates and JSON syntax."
  (with-temp-buffer
    (insert "{\"ok\":\"\\u00e9\",\"surrogate\":\"\\uD83D\\uDE00\",\"q\":\"\\u0022\",\"esc\":\"\\\\u00e9\"}")
    (restclient--prettify-json-unicode)
    (should (equal (buffer-string)
                   "{\"ok\":\"é\",\"surrogate\":\"\\uD83D\\uDE00\",\"q\":\"\\u0022\",\"esc\":\"\\\\u00e9\"}"))))

(ert-deftest dc-test/restclient-sse-text-mode-no-prompt ()
  "Non-matching SSE response in text-mode does not prompt for comment syntax."
  (let ((restclient--request-time-start (current-time))
        (restclient--request-time-end (current-time)))
    (with-temp-buffer
      (insert "HTTP/1.1 200 OK\n"
              "Content-Type: text/event-stream\n\n"
              "data: hello\n")
      (goto-char (point-min))
      (restclient--prettify-response "GET" "https://example.com/events")
      (should (string-match-p "data: hello" (buffer-string))))))

(ert-deftest dc-test/restclient-jump-prev-first-line ()
  "Jumps back to a single-line first request at point-min."
  (with-temp-buffer
    (insert "GET https://example.com/1\n"
            "#\n"
            "GET https://example.com/2\n")
    (goto-char (point-max))
    (restclient-jump-prev)
    (should (= (point) (point-min)))))

;;; csharp-ts-mode-navigation tests

(ert-deftest dc-test/ctsn-method-and-lambda-navigation ()
  "Option A defun nav steps through lambdas; method nav skips lambdas and advances."
  (skip-unless (and (fboundp 'treesit-language-available-p)
                    (treesit-language-available-p 'c-sharp)))
  (with-temp-buffer
    (insert "namespace Demo {\n"
            "  public class Outer {\n"
            "    public int FirstMethod(int x) {\n"
            "      var a = x;\n"
            "      Func<int, int> f = (int n) => {\n"
            "        var r = n * 2;\n"
            "        return r;\n"
            "      };\n"
            "      return a;\n"
            "    }\n"
            "    public int SecondMethod() => 42;\n"
            "    public class Inner {\n"
            "      public void InnerMethod() {}\n"
            "    }\n"
            "  }\n"
            "}\n")
    (let ((csharp-ts-mode-hook '(ctsn/setup))
          (treesit-font-lock-level 1))
      (csharp-ts-mode))
    ;; Inside lambda: C-M-a / C-M-e land on lambda, C-< / C-> skip to FirstMethod.
    (goto-char (point-min))
    (search-forward "var r =")
    (should (equal (treesit-add-log-current-defun) "Outer.FirstMethod"))
    (treesit-beginning-of-defun)
    (should (= (line-number-at-pos) 5))
    (search-forward "var r =")
    (treesit-end-of-defun)
    (should (= (line-number-at-pos) 8))
    (goto-char (point-min))
    (search-forward "var r =")
    (ctsn/beginning-of-method)
    (should (= (line-number-at-pos) 3))
    (ctsn/end-of-method)
    (should (= (line-number-at-pos) 10))
    ;; Second call to ctsn/end-of-method advances to SecondMethod (does not get stuck).
    (ctsn/end-of-method)
    (should (= (line-number-at-pos) 11))
    ;; Nested class: repeated ctsn/end-of-class advances from Inner to Outer.
    (goto-char (point-min))
    (search-forward "InnerMethod")
    (ctsn/end-of-class)
    (should (= (line-number-at-pos) 14))
    (ctsn/end-of-class)
    (should (= (line-number-at-pos) 15))))

;;; dcjava tests

(ert-deftest dc-test/dcjava-latest-gformat-jar-version-sort ()
  "Picks 1.24.0 over 1.9.0 using version-aware sorting."
  (let ((tmp (make-temp-file "dc-test-gformat-" t)))
    (unwind-protect
        (progn
          (with-temp-file (file-name-concat tmp "google-java-format-1.9.0-all-deps.jar"))
          (with-temp-file (file-name-concat tmp "google-java-format-1.24.0-all-deps.jar"))
          (should (string-suffix-p
                   "google-java-format-1.24.0-all-deps.jar"
                   (dcjava--latest-gformat-jar tmp))))
      (delete-directory tmp t))))

(ert-deftest dc-test/dcjava-inferred-package-name ()
  "Infers Java package from /java/ or org/com/io/net directory roots."
  (let ((default-directory "/tmp/proj/src/main/java/com/example/foo/"))
    (should (equal (dcjava--inferred-package-name) "com.example.foo"))
    (should (equal (dcjava/inferred-package-statement) "package com.example.foo;"))))

(ert-deftest dc-test/dcjava-add-import-deduplicates-above-point ()
  "Detects existing imports even when point is above them."
  (with-temp-buffer
    (insert "package com.example;\n\nimport java.util.List;\n\nclass A {}\n")
    (goto-char (point-min))
    (dcjava--add-one-import-statement "java.util" "List")
    (should (= (how-many "^import java\\.util\\.List;" (point-min) (point-max)) 1))))

(ert-deftest dc-test/dcjava-heuristic-package-match ()
  "Auto-selects package matching existing buffer imports."
  (with-temp-buffer
    (insert "import com.fasterxml.jackson.databind.ObjectMapper;\n")
    (should (equal (dcjava--find-heuristic-package-match
                    '("org.codehaus.jackson.node" "com.fasterxml.jackson.node"))
                   "com.fasterxml.jackson.node"))))

(ert-deftest dc-test/dcjava-wacapps-dir-trailing-slash ()
  "Fallback to dcjava-wacapps-default-home always includes a trailing slash."
  (let ((default-directory "/tmp/")
        (dcjava-wacapps-default-home "/tmp/fake-wacapps"))
    (should (string-suffix-p "/" (dcjava/wacapps-dir)))))

(ert-deftest dc-test/edit-copy-symbol-at-point ()
  "Copies the full symbol from anywhere inside it, or signals user-error."
  (let (kill-ring)
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "(let ((smart-compile-build-root-directory default-directory)))")
      (goto-char (point-min))
      (search-forward "compil")
      (dc-edit/copy-symbol-at-point)
      (should (equal (car kill-ring) "smart-compile-build-root-directory")))
    (with-temp-buffer
      (insert "   ")
      (goto-char 2)
      (should-error (dc-edit/copy-symbol-at-point) :type 'user-error))))

(ert-deftest dc-test/dired-scp-requires-remote-dest ()
  "Signals user-error when copying from local Dired with no remote base or window."
  (let ((dc-dired-remote-base nil)
        (dc-dired-remote-history nil)
        (default-directory "/tmp/"))
    (cl-letf (((symbol-function 'dc-dired--other-window-dired-dir) (lambda (_) nil)))
      (should-error
       (dc-dired--copy-files-to '("/tmp/foo.txt") "SCP %d: "
                                dc-dired-remote-base 'dc-dired-remote-history
                                #'identity)
       :type 'user-error))))

;;; lorem tests

(ert-deftest dc-test/lorem-both-modes ()
  "Generates random-word and verbatim-sentence paragraphs and errors on missing file."
  (let ((tmp (make-temp-file "dc-test-lorem-" nil ".txt")))
    (unwind-protect
        (progn
          (with-temp-file tmp
            (insert "Alpha beta gamma delta.\n"
                    "Epsilon zeta eta theta iota kappa lambda mu.\n"))
          (let ((lorem-current-source-file tmp)
                (lorem-text-list nil)
                (lorem--word-pool nil)
                (lorem--sentence-length-range nil))
            (let ((lorem-generation-mode 'random-words))
              (with-temp-buffer
                (lorem-ipsum)
                (should (equal lorem--sentence-length-range '(4 . 8)))
                (should (string-match-p "\\`[A-Z].*\\.\\'" (buffer-string)))
                (should-not (string-match-p "  " (buffer-string)))))
            (let ((lorem-generation-mode 'verbatim-sentences))
              (with-temp-buffer
                (lorem-ipsum)
                (should (or (string-search "Alpha beta gamma delta." (buffer-string))
                            (string-search "Epsilon zeta eta theta iota kappa lambda mu."
                                           (buffer-string))))))))
      (when (file-exists-p tmp) (delete-file tmp))))
  (let ((lorem-current-source-file "/nonexistent/lorem-missing.txt")
        (lorem-text-list nil)
        (lorem--word-pool nil)
        (lorem--sentence-length-range nil))
    (should-error (with-temp-buffer (lorem-ipsum)) :type 'user-error)))

;;; dino-netrc tests

(ert-deftest dc-test/netrc-parsing-and-auth ()
  "Handles multiline, reversed tokens, substrings, quotes, first-match, and missing host."
  (let ((tmp (make-temp-file "dc-test-netrc-" nil ".netrc")))
    (unwind-protect
        (progn
          (with-temp-file tmp
            (insert "# comment line\n"
                    "machine my-login-host.example.com\n"
                    "  password \"p@ss with spaces\"\n"
                    "  login alice\n\n"
                    "machine submachine.example.com login nondefault password s3cr3t\n"
                    "machine my-login-host.example.com login second password ignored\n"))
          (let ((dino-netrc-file tmp))
            (should (equal (dino-netrc-find "my-login-host.example.com")
                           '("my-login-host.example.com" "alice" "p@ss with spaces")))
            (should (equal (dino-netrc-find "submachine.example.com")
                           '("submachine.example.com" "nondefault" "s3cr3t")))
            (should (equal (dino-netrc-basic-auth-header "submachine.example.com")
                           (concat "Basic " (base64-encode-string "nondefault:s3cr3t" t))))
            (should-error (dino-netrc-basic-auth-header "unknown.example.com")
                          :type 'user-error)))
      (when (file-exists-p tmp) (delete-file tmp)))))

(provide 'tests-for-local-elisp)

;;; tests-for-local-elisp.el ends here
