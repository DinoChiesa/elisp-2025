;;; dc-cloud.el --- Cloud, OAuth, and API utilities for Dino -*- coding: utf-8; lexical-binding: t; -*-

;; Author: Dino Chiesa
;; Package-Requires: ((emacs "29.1") (json "1.4") (s "1.12.0"))
;; Keywords: cloud, oauth, gcp, apigee

;;; Commentary:
;; Utilities for Google Cloud token management, service account auth,
;; OAuth PKCE generation, Apigee helpers, and GitHub repository creation.

;;; Code:

(require 'json)
(require 's)
(require 'subr-x)

(declare-function magit-toplevel "magit" (&optional dir))
(declare-function magit-git-repo-p "magit" (dir))
(declare-function magit-get "magit" (&rest args))
(declare-function magit-list-remote-names "magit" ())
(declare-function magit-remote-add "magit" (remote url))
(declare-function ghub-get-user-name "ghub" (&optional host))
(declare-function ghub-post "ghub" (resource &optional payload params extra-headers noerror unpaginate auth reader timeout silent))

(defun dc-cloud/get-apigee-edge-cached-token (cache-file username &optional mgmt-endpt login-endpt)
  "Parse the json CACHE-FILE and extract the token."
  (let ((cache-file (expand-file-name cache-file)))
    (and
     (file-exists-p cache-file)
     (let* ((mgmt-endpt (or mgmt-endpt "https://api.enterprise.apigee.com"))
            (login-endpt (or login-endpt "https://login.apigee.com"))
            (jsonkey (concat username "##" mgmt-endpt "##" login-endpt)))
       (let ((json (json-read-file cache-file)))
         (cdr
          (assoc 'access_token
                 (cdr (assoc (intern jsonkey) json)))))))))

(defun dc-cloud/googleapis-project-id (json-keyfile)
  "Parse the json keyfile and extract the project id."
  (and
   (file-exists-p json-keyfile)
   (cdr (assoc 'project_id (json-read-file json-keyfile)))))

(defvar dc-cloud-gcloud-auth-cache-ttl (* 8 60)
  "Number of seconds to cache a valid gcloud token. Defaults to 480 (8 minutes).")

(defvar dc-cloud--gcloud-token-cache (make-hash-table :test 'equal)
  "Hash table to store gcloud tokens.
Key is \"tokentype[:service-account]\", value is (timestamp . token-string).")

(defun dc-cloud--gcloud-auth-print-token (tokentype &optional service-account)
  "Return output of $(gcloud auth print-{identity,access}-token).
If SERVICE-ACCOUNT (an email address) is non-nil and non-empty, passes
`--impersonate-service-account=SERVICE-ACCOUNT'.
Memoizes the result for a period of `dc-cloud-gcloud-auth-cache-ttl' ONLY if
the token starts with \"ya29.\" (for access tokens) or \"ey\" (for
identity tokens)."
  (let* ((sa (and (stringp service-account)
                  (not (string-empty-p (string-trim service-account)))
                  (string-trim service-account)))
         (cache-key (if sa (format "%s:%s" tokentype sa) tokentype))
         (now (float-time))
         (cache-entry (gethash cache-key dc-cloud--gcloud-token-cache))
         (cache-age (if cache-entry (- now (car cache-entry)) 1.0e+INF)))
    (if (and cache-entry (< cache-age dc-cloud-gcloud-auth-cache-ttl))
        ;; Cache Hit: Return the stored string
        (cdr cache-entry)
      ;; Cache Miss (or expired): Run the expensive shell command
      (let* ((gcloud-pgm "gcloud")
             (app-default (if sa "" "application-default "))
             (impersonate (if sa
                              (format " --impersonate-service-account=%s"
                                      (shell-quote-argument sa))
                            ""))
             (command-string (format "%s auth %sprint-%s-token%s"
                                     gcloud-pgm app-default tokentype impersonate))
             (output (string-trim (shell-command-to-string command-string)))
             (lines (split-string output "\n"))
             (token (string-trim (car (last lines)))))
        ;; Conditional Memoization: Only store in hash table if valid
        (when (and (stringp token)
                   (or (string-prefix-p "ya29." token)
                       (string-prefix-p "ey" token))) ;; Check for JWTs too
          (puthash cache-key (cons now token) dc-cloud--gcloud-token-cache))
        token))))

(defun dc-cloud/gcloud-auth-print-access-token (&optional service-account)
  "Return output of $(gcloud auth print-access-token).
If SERVICE-ACCOUNT is provided, impersonate that service account email."
  (interactive)
  (let ((tok (dc-cloud--gcloud-auth-print-token "access" service-account)))
    (when (called-interactively-p 'interactive)
      (kill-new tok)
      (message "%s" tok))
    tok))

(defun dc-cloud/gcloud-auth-print-identity-token (&optional service-account)
  "Return output of $(gcloud auth print-identity-token).
If SERVICE-ACCOUNT is provided, impersonate that service account email."
  (interactive)
  (let ((tok (dc-cloud--gcloud-auth-print-token "identity" service-account)))
    (when (called-interactively-p 'interactive)
      (kill-new tok)
      (message "%s" tok))
    tok))

(defun dc-cloud/googleapis-token-for-sa (json-keyfile)
  "Generate and return a new OAuth token for googleapis.com for a service account,
given a JSON-KEYFILE that contains a downloaded JSON Key. This
method of authenticating is a Bad Idea in general."
  (let ((project-id (dc-cloud/googleapis-project-id json-keyfile)))
    (and
     project-id
     (let* ((command-string
             (format "node ~/dev/apigee-edge-js-examples/getToken.js -J %s -o %s -v"
                     (shell-quote-argument (expand-file-name json-keyfile))
                     (shell-quote-argument project-id)))
            (output (string-trim (shell-command-to-string command-string)))
            (lines (split-string output "\n")))
       (string-trim (car (last lines)))))))

(defun dc-cloud/copy-value-from-key-into-killring (key)
  "Extract a value from the secure keystore into the killring, using KEY."
  (interactive "sKey: ")
  (let ((buf (get-buffer "pwds.txt.gpg"))
        (regexp (concat "^[ \t]*\\b" (regexp-quote key) "\\b.+ \\([^ \r\n]+\\)$")))
    (if buf
        (let ((result
               (with-current-buffer buf
                 (save-excursion
                   (save-restriction
                     (widen)
                     (goto-char (point-min))
                     (if (re-search-forward regexp nil t)
                         (or (match-string-no-properties 1) 1)
                       2))))))
          (cond
           ((numberp result)
            (message "Not found")
            (kill-new "--"))
           (t
            (kill-new result)
            (message "Found"))))
      (kill-new "xx")
      (message "No buffer pwds.txt.gpg"))))

(defun dc-cloud/buganizer-open ()
  "Convert buganizer ticket to URL and open in browser."
  (interactive)
  (let ((bounds (if (use-region-p)
                    (cons (region-beginning) (region-end))
                  (bounds-of-thing-at-point 'filename))))
    (when bounds
      (let* ((raw-text (string-trim
                        (buffer-substring-no-properties (car bounds) (cdr bounds))
                        "[^[:alnum:]]+" "[^[:alnum:]]+"))
             (ticket-id (s-chop-prefixes '("b/" "b") raw-text)))
        (if (string-match-p "\\`[0-9]+\\'" ticket-id)
            (browse-url (concat "https://b.corp.google.com/issues/" ticket-id))
          (message "Not a Buganizer ticket ID: %s" raw-text))))))

(defun dc-cloud/pkce-s256-code-challenge (verifier)
  "Generate a S256 code challenge from a given VERIFIER: produce
a base64-url-encoded version of a SHA256 of the given verifier."
  (base64url-encode-string (secure-hash 'sha256 verifier nil nil t) t))

(defun dc-cloud/create-github-repo (&optional dir)
  "Create a GitHub repository for the current project.
When called interactively with a prefix arg, prompt for DIR.
Otherwise, use DIR if non-nil, or the current `magit-toplevel'."
  (interactive
   (list (when current-prefix-arg
           (require 'magit nil t)
           (read-directory-name "Local repo directory: "
                                (or (and (fboundp 'magit-toplevel) (magit-toplevel default-directory))
                                    default-directory)))))
  (unless (require 'magit nil t)
    (user-error "Package `magit' is not available"))
  (unless (require 'ghub nil t)
    (user-error "Package `ghub' is not available"))
  (let* ((default-directory (expand-file-name
                             (or dir (magit-toplevel default-directory) default-directory)))
         (repo-name (file-name-nondirectory (directory-file-name default-directory)))
         (gh-user (magit-get "github.user"))
         (git-user (magit-get "user.name"))
         (user (ghub-get-user-name "api.github.com")))
    (unless (magit-git-repo-p default-directory)
      (user-error "Directory '%s' is not a Git repository. Run 'magit-init' first" default-directory))
    (unless gh-user
      (user-error "Your GitHub username is not set. Run: git config --global github.user <your-handle>"))
    (unless git-user
      (user-error "Git name not set! Run: git config --global user.name \"Your Name\""))
    (unless user
      (user-error "Could not determine GitHub username. Check your git config or auth-source (~/.authinfo?)"))
    (if (member "origin" (magit-list-remote-names))
        (user-error "Remote 'origin' already exists in this repository")
      (condition-case err
          (progn
            (ghub-post "/user/repos" `((name . ,repo-name)))
            (magit-remote-add "origin" (format "git@github.com:%s/%s.git" user repo-name))
            (message "Successfully created and linked GitHub repo: %s/%s" user repo-name))
        (error (message "GitHub API Error: %s" (error-message-string err)))))))

(provide 'dc-cloud)

;;; dc-cloud.el ends here
