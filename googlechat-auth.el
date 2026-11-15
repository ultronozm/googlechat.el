;;; -*- lexical-binding: t; -*-
;;; googlechat-auth.el --- Google Chat desktop authorization

;; Copyright (C) 2026  Paul D. Nelson

;; Author: Paul D. Nelson <ultrono@gmail.com>
;; Maintainer: Paul D. Nelson <ultrono@gmail.com>

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;; Browser authorization with a temporary loopback callback and PKCE.
;; oauth2.el handles token exchange.  This client keeps its own private
;; JSON token cache, so background refresh does not require a GPG prompt.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'oauth2)
(require 'subr-x)
(require 'url-util)

(defgroup googlechat nil "Google Chat in Emacs." :group 'applications)

(defcustom googlechat-directory
  (expand-file-name "googlechat/" (or (getenv "XDG_CONFIG_HOME") "~/.config/"))
  "Directory for private Google Chat credentials and preferences."
  :type 'directory)

(defvar googlechat-auth--token nil)
(defvar googlechat-auth--client-cache nil)
(defvar googlechat-auth--pending nil)
(defvar googlechat-auth-login-hook nil
  "Hook run after successful browser authorization.")

(defconst googlechat-auth--authorization-url "https://accounts.google.com/o/oauth2/v2/auth")
(defconst googlechat-auth--token-url "https://oauth2.googleapis.com/token")

(defun googlechat-auth--file (name)
  "Return private file NAME."
  (expand-file-name name googlechat-directory))

(defun googlechat-auth--read (name)
  "Read JSON from private file NAME, or return nil if absent."
  (when (file-exists-p (googlechat-auth--file name))
    (when (string-suffix-p ".gpg" name) (require 'epa-file))
    (with-temp-buffer
      (insert-file-contents (googlechat-auth--file name))
      (json-parse-buffer :object-type 'alist :array-type 'list
                         :null-object nil :false-object nil))))

(defun googlechat-auth--write (name value)
  "Atomically save VALUE as private JSON file NAME."
  (let ((directory (file-name-as-directory (expand-file-name googlechat-directory))))
    (make-directory directory t)
    (set-file-modes directory #o700)
    (let ((temporary (make-temp-file (expand-file-name ".googlechat-" directory))))
      (unwind-protect
          (progn
            (set-file-modes temporary #o600)
            (let ((coding-system-for-write 'utf-8-unix))
              (write-region (json-serialize value :null-object nil :false-object :false)
                            nil temporary nil 'silent))
            (rename-file temporary (expand-file-name name directory) t))
        (when (file-exists-p temporary) (delete-file temporary))))))

;;;###autoload
(defun googlechat-import-client (file)
  "Import a Google OAuth Desktop app client JSON FILE."
  (interactive "fGoogle OAuth Desktop app JSON: ")
  (let* ((data (with-temp-buffer
                 (insert-file-contents file)
                 (json-parse-buffer :object-type 'alist)))
         (client (alist-get 'installed data)))
    (unless (and (stringp (alist-get 'client_id client))
                 (stringp (alist-get 'client_secret client)))
      (user-error "Choose an OAuth Desktop app JSON, containing an installed object"))
    (googlechat-auth--write "client.json" data)
    (setq googlechat-auth--token nil)
    (message "Imported Google OAuth client; run M-x googlechat-login")))

;;;###autoload
(defun googlechat-set-client (client-id client-secret)
  "Save a Google OAuth desktop CLIENT-ID and CLIENT-SECRET privately.
Use this when the two values were copied instead of downloading JSON.
Interactively, the secret is entered without echo or minibuffer history."
  (interactive (list (read-string "Google OAuth desktop client ID: ")
                     (read-passwd "Google OAuth client secret: ")))
  (let ((id (string-trim client-id))
        (secret (string-trim client-secret)))
    (unless (and (not (string-empty-p id)) (not (string-empty-p secret)))
      (user-error "Both the desktop client ID and secret are required"))
    (googlechat-auth--write
     "client.json" `((installed . ((client_id . ,id) (client_secret . ,secret)))))
    (setq googlechat-auth--token nil)
    (message "Saved Google OAuth client; run M-x googlechat-login")))

(defun googlechat-auth--client-name ()
  "Return the client filename, preferring an encrypted client JSON."
  (cl-find-if (lambda (name) (file-exists-p (googlechat-auth--file name)))
              '("client.json.gpg" "client.json")))

(defun googlechat-auth-configured-p ()
  "Return non-nil when a client credential file exists, without decrypting it."
  (not (null (googlechat-auth--client-name))))

(defun googlechat-auth--client ()
  "Return the configured desktop client, decrypting an encrypted JSON once.
The decrypted credentials stay in memory until their source file changes."
  (let* ((name (or (googlechat-auth--client-name)
                   (user-error "Run M-x googlechat-setup to configure a Google OAuth client")))
         (file (googlechat-auth--file name))
         (stamp (file-attribute-modification-time (file-attributes file)))
         (key (list file stamp)))
    (unless (equal key (car googlechat-auth--client-cache))
      (let ((client (alist-get 'installed (googlechat-auth--read name))))
        (unless (and (stringp (alist-get 'client_id client))
                     (not (string-empty-p (alist-get 'client_id client)))
                     (stringp (alist-get 'client_secret client))
                     (not (string-empty-p (alist-get 'client_secret client))))
          (user-error "Client JSON needs installed.client_id and installed.client_secret"))
        (setq googlechat-auth--client-cache (cons key client))))
    (cdr googlechat-auth--client-cache)))

(defun googlechat-auth--random ()
  "Return a cryptographically random URL-safe string for OAuth and IDs."
  (with-temp-buffer
    (unless (zerop (call-process "openssl" nil t nil "rand" "-base64" "32"))
      (error "openssl rand failed"))
    (string-remove-suffix "="
                          (string-replace "/" "_"
                                          (string-replace "+" "-"
                                                          (string-trim (buffer-string)))))))

(defun googlechat-auth--scopes (read-only)
  "Return OAuth scopes for READ-ONLY or full chat access."
  (mapconcat #'identity
             (list "openid" "https://www.googleapis.com/auth/userinfo.profile"
                   "https://www.googleapis.com/auth/chat.spaces.readonly"
                   "https://www.googleapis.com/auth/chat.memberships.readonly"
                   (if read-only
                       "https://www.googleapis.com/auth/chat.messages.readonly"
                     "https://www.googleapis.com/auth/chat.messages"))
             " "))

(defun googlechat-auth--save-response (response client &optional read-only)
  "Cache token RESPONSE for CLIENT and READ-ONLY access."
  (unless (stringp (alist-get 'access_token response))
    (error "Google OAuth: %s"
           (or (alist-get 'error_description response)
               (alist-get 'error response) "No access token returned")))
  (let ((refresh (or (alist-get 'refresh_token response)
                     (alist-get 'refresh_token googlechat-auth--token))))
    (setq googlechat-auth--token
          `((access_token . ,(alist-get 'access_token response))
            (refresh_token . ,refresh)
            (client_id . ,(alist-get 'client_id client))
            (expires_at . ,(+ (float-time) (or (alist-get 'expires_in response) 3600)))
            (scope . ,(or (alist-get 'scope response)
                         (alist-get 'scope googlechat-auth--token)
                         (googlechat-auth--scopes read-only)))))
    (googlechat-auth--write "token.json" googlechat-auth--token)))

(defun googlechat-auth-token (&optional force)
  "Return a cached access token, refreshing it when needed or FORCE is non-nil."
  (let ((client (googlechat-auth--client)))
    (unless googlechat-auth--token
      (setq googlechat-auth--token (googlechat-auth--read "token.json")))
    (unless (equal (alist-get 'client_id client)
                   (alist-get 'client_id googlechat-auth--token))
      (setq googlechat-auth--token nil))
    (unless googlechat-auth--token
      (user-error "Sign in first with M-x googlechat-login"))
    (when (or force (< (or (alist-get 'expires_at googlechat-auth--token) 0)
                        (+ (float-time) 60)))
      (unless (alist-get 'refresh_token googlechat-auth--token)
        (user-error "Google supplied no refresh token; run M-x googlechat-login"))
      (let* ((oauth2-debug nil)
             (url-show-status nil)
             (response
              (with-timeout (20 (error "Google OAuth refresh timed out; try again"))
                (oauth2-make-access-request
                 googlechat-auth--token-url
                 (url-build-query-string
                  `(("grant_type" "refresh_token")
                    ("client_id" ,(alist-get 'client_id client))
                    ("client_secret" ,(alist-get 'client_secret client))
                    ("refresh_token" ,(alist-get 'refresh_token googlechat-auth--token))))))))
        (googlechat-auth--save-response response client)))
    (alist-get 'access_token googlechat-auth--token)))

(defun googlechat-auth-read-only-p ()
  "Return non-nil unless the cached token grants writing messages."
  (not (member "https://www.googleapis.com/auth/chat.messages"
               (split-string (or (alist-get 'scope googlechat-auth--token) "")))))

(defun googlechat-auth-cancel ()
  "Close a pending OAuth callback listener."
  (interactive)
  (when googlechat-auth--pending
    (when-let* ((timer (plist-get googlechat-auth--pending :timer)))
      (cancel-timer timer))
    (when-let* ((server (plist-get googlechat-auth--pending :server)))
      (when (process-live-p server) (delete-process server)))
    (dolist (connection (plist-get googlechat-auth--pending :connections))
      (when (process-live-p connection) (delete-process connection)))
    (setq googlechat-auth--pending nil)))

(defun googlechat-auth--reply (process status text)
  "Send HTTP STATUS and TEXT to callback PROCESS, then close it."
  (let ((body (encode-coding-string text 'utf-8)))
    (process-send-string
     process (format (concat "HTTP/1.1 %s\r\nContent-Type: text/plain; charset=utf-8\r\n"
                             "Content-Length: %d\r\nConnection: close\r\n"
                             "Cache-Control: no-store\r\n\r\n%s")
                     status (string-bytes body) body)))
  (delete-process process))

(defun googlechat-auth--exchange (pending code)
  "Exchange authorization CODE from PENDING for a stored token."
  (condition-case err
      (let* ((client (plist-get pending :client))
             (oauth2-debug nil)
             (url-show-status nil)
             (token
              (with-timeout (20 (error "Google OAuth token exchange timed out"))
                (oauth2-request-access
                 googlechat-auth--authorization-url googlechat-auth--token-url
                 (alist-get 'client_id client) (alist-get 'client_secret client) code
                 (plist-get pending :redirect) "chat.googleapis.com"
                 (plist-get pending :verifier)))))
        ;; A new login must not inherit a different account's refresh token.
        (setq googlechat-auth--token nil)
        (googlechat-auth--save-response (oauth2-token-access-response token) client
                                      (plist-get pending :read-only))
        (message "Google Chat authorized")
        (run-hooks 'googlechat-auth-login-hook))
    (error (message "Google Chat login failed: %s" (error-message-string err)))))

(defun googlechat-auth--filter (process chunk)
  "Handle one HTTP callback PROCESS, accumulating possibly partial CHUNKs."
  (let ((request (concat (process-get process 'request) chunk)))
    (process-put process 'request request)
    (cond
     ((> (length request) 8192)
      (googlechat-auth--reply process "413 Content Too Large" "Request too large."))
     ((string-match "\r\n\r\n" request)
      (let* ((target (and (string-match "\\`GET \\([^ ]+\\) HTTP/1\\.[01]\r\n" request)
                          (match-string 1 request)))
             (parts (and target (split-string target "?")))
             (query (and (cadr parts) (url-parse-query-string (cadr parts))))
             (state (cadr (assoc "state" query)))
             (code (cadr (assoc "code" query)))
             (pending googlechat-auth--pending))
        (cond
         ((not (equal (car parts) "/oauth2/callback"))
          (googlechat-auth--reply process "404 Not Found" "Unknown callback path."))
         ((or (not pending) (not (equal state (plist-get pending :state))))
          (googlechat-auth--reply process "403 Forbidden" "Invalid OAuth state."))
         ((assoc "error" query)
          (googlechat-auth--reply process "200 OK" "Authorization declined. Return to Emacs.")
          (googlechat-auth-cancel)
          (message "Google authorization declined: %s" (cadr (assoc "error" query))))
         ((not code)
          (googlechat-auth--reply process "400 Bad Request" "Missing authorization code."))
         (t
          (googlechat-auth--reply process "200 OK" "Authorization received. You can return to Emacs.")
          (googlechat-auth-cancel)
          (run-at-time 0 nil #'googlechat-auth--exchange pending code))))))))

;;;###autoload
(defun googlechat-login (&optional read-only)
  "Sign into Google Chat in the browser, with optional READ-ONLY access.
With a prefix argument, request only read access, which does not require
configuring a Google Chat app.  Credentials are stored in private files
under `googlechat-directory'."
  (interactive "P")
  (let* ((client (googlechat-auth--client))
         (state (googlechat-auth--random))
         (verifier (googlechat-auth--random))
         (challenge (string-remove-suffix
                     "=" (base64url-encode-string (secure-hash 'sha256 verifier nil nil t)))))
    (googlechat-auth-cancel)
    (let* ((server (make-network-process
                    :name "googlechat-oauth" :server t :host "127.0.0.1" :service t
                    :family 'ipv4 :coding 'binary :noquery t
                    :filter #'googlechat-auth--filter
                    :log (lambda (_server connection _message)
                           (set-process-query-on-exit-flag connection nil)
                           (push connection (plist-get googlechat-auth--pending :connections)))))
           (redirect (format "http://127.0.0.1:%s/oauth2/callback"
                             (process-contact server :service))))
      (setq googlechat-auth--pending
            (list :server server :state state :verifier verifier :client client
                  :redirect redirect :read-only read-only
                  :timer (run-at-time
                          300 nil (lambda ()
                                    (googlechat-auth-cancel)
                                    (message "Google Chat login timed out; run googlechat-login again")))))
      (condition-case err
          (browse-url
           (concat googlechat-auth--authorization-url "?"
                   (url-build-query-string
                    `(("client_id" ,(alist-get 'client_id client))
                      ("redirect_uri" ,redirect) ("response_type" "code")
                      ("scope" ,(googlechat-auth--scopes read-only))
                      ("state" ,state) ("code_challenge" ,challenge)
                      ("code_challenge_method" "S256")
                      ("access_type" "offline") ("prompt" "consent")))))
        (error (googlechat-auth-cancel) (signal (car err) (cdr err))))
      (message "Finish Google authorization in your browser"))))

(provide 'googlechat-auth)
;;; googlechat-auth.el ends here
