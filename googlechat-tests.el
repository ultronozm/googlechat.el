;;; -*- lexical-binding: t; -*-
;;; googlechat-tests.el --- Tests for native Google Chat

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

;;; Code:

(require 'ert)
(require 'googlechat)
(require 'googlechat-attention)

(defmacro googlechat-test--private (&rest body)
  "Run BODY with isolated credentials and preferences."
  (declare (indent 0))
  `(let ((googlechat-directory (make-temp-file "googlechat-test-" t))
         (googlechat-auth--token nil)
         (googlechat--preferences nil)
         (googlechat--preferences-loaded nil))
     (unwind-protect (progn ,@body)
       (googlechat-auth-cancel)
       (delete-directory googlechat-directory t))))

(defmacro googlechat-test--room (&rest body)
  "Run BODY in a temporary conversation buffer."
  (declare (indent 0))
  `(with-temp-buffer
     (googlechat-mode)
     (setq googlechat--space '((name . "spaces/test") (displayName . "Test")))
     ,@body))

(defun googlechat-test--message (number &optional text)
  "Make a message with NUMBER and optional TEXT."
  `((name . ,(format "spaces/test/messages/%s" number))
    (createTime . ,(format "2026-11-15T12:00:%02dZ" number))
    (text . ,(or text (format "message %s" number)))
    (sender . ((name . "users/test") (displayName . "Test sender")))
    (thread . ((name . "spaces/test/threads/topic")))))

(defmacro googlechat-test--attention (names &rest body)
  "Run BODY with chat buffers bound to NAMES and isolated unread state."
  (declare (indent 1))
  (let ((buffers (make-symbol "buffers")))
    `(googlechat-test--private
       (let* ((tracking-buffers nil)
              (tracking-mode-line-buffers "")
              (googlechat-attention--pending nil)
              (googlechat-attention-mode nil)
              (googlechat--self "users/me")
              (,buffers (mapcar (lambda (_name)
                                  (let ((buffer (generate-new-buffer " *chat-attention-test*")))
                                    (with-current-buffer buffer
                                      (googlechat-mode)
                                      (setq googlechat--space '((name . "spaces/test"))))
                                    buffer))
                                ',names)))
         (unwind-protect
             (cl-destructuring-bind ,names ,buffers
               (googlechat-attention-mode 1)
               ,@body)
           (googlechat-attention-mode -1)
           (mapc (lambda (buffer) (when (buffer-live-p buffer) (kill-buffer buffer))) ,buffers))))))

(ert-deftest googlechat-attention-tracks-new-incoming-chats-in-arrival-order ()
  (googlechat-test--attention (first second)
    (with-current-buffer first
      (googlechat--merge (list (googlechat-test--message 1)) t)
      (let ((own (copy-tree (googlechat-test--message 2))))
        (setf (alist-get 'sender own) '((name . "users/me")))
        (googlechat--merge (list own)))
      (should-not googlechat-attention--pending)
      (googlechat--merge (list (googlechat-test--message 3))))
    (with-current-buffer second (googlechat--merge (list (googlechat-test--message 4))))
    (with-current-buffer first (googlechat--merge (list (googlechat-test--message 5))))
    (should (equal googlechat-attention--pending (list first second)))
    (should (equal (substring-no-properties googlechat-attention--indicator) " GC:2"))))

(ert-deftest googlechat-attention-jump-and-prefix-selection ()
  (googlechat-test--attention (first second quiet)
    (with-current-buffer first (googlechat--merge (list (googlechat-test--message 1))))
    (with-current-buffer second (googlechat--merge (list (googlechat-test--message 2))))
    (let (visited)
      (cl-letf (((symbol-function 'pop-to-buffer)
                 (lambda (buffer &rest _) (setq visited buffer))))
        (googlechat-attention-jump)
        (should (eq visited first))
        (should (equal googlechat-attention--pending (list second)))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_prompt table &rest _)
                     (let ((names (all-completions "" table)))
                       (should (equal (car names) (buffer-name second)))
                       (should (member (buffer-name first) names))
                       (should (member (buffer-name quiet) names))
                       (should (= (length names) 3)))
                     (buffer-name quiet))))
          (googlechat-attention-jump '(4)))
        (should (eq visited quiet))
        (should (equal googlechat-attention--pending (list second)))
        (googlechat-attention-jump)
        (should (eq visited second))
        (should-not googlechat-attention--pending)
        (should (equal googlechat-attention--indicator ""))))))

(ert-deftest googlechat-attention-survives-renaming-and-clears-on-visit-or-kill ()
  (googlechat-test--attention (first second)
    (with-current-buffer first
      (googlechat--merge (list (googlechat-test--message 1)))
      (rename-buffer (generate-new-buffer-name " *renamed-chat-attention-test*")))
    (with-current-buffer second (googlechat--merge (list (googlechat-test--message 2))))
    (should (equal googlechat-attention--pending (list first second)))
    (save-window-excursion
      (switch-to-buffer first)
      (run-hooks 'post-command-hook)
      (should (equal googlechat-attention--pending (list second))))
    (kill-buffer second)
    (should-not googlechat-attention--pending)
    (should (equal googlechat-attention--indicator ""))))

(ert-deftest googlechat-attention-jump-reuses-an-existing-tab ()
  (googlechat-test--attention (first second)
    (let ((tab-bar-mode t))
      (save-window-excursion
        (unwind-protect
            (progn
              (switch-to-buffer first)
              (tab-bar-new-tab)
              (switch-to-buffer second)
              (with-current-buffer first (googlechat--merge (list (googlechat-test--message 1))))
              (let ((tabs (length (tab-bar-tabs))))
                (googlechat-attention-jump)
                (should (eq (window-buffer (selected-window)) first))
                (should (= (length (tab-bar-tabs)) tabs))
                (should-not googlechat-attention--pending)))
          (tab-bar-close-other-tabs))))))

(ert-deftest googlechat-conversation-names-survive-async-member-responses ()
  (googlechat-test--private
    (let ((googlechat--spaces nil)
          (googlechat--users (make-hash-table :test #'equal))
          (googlechat--self "users/me")
          (googlechat--list-busy nil)
          callbacks)
      (googlechat-test--room
        (setq googlechat--space '((name . "spaces/alice")))
        (insert "unsent draft")
        (cl-letf (((symbol-function 'googlechat--collect)
                   (lambda (path _key _params then _else &optional _accumulated)
                     (if (equal path "/v1/spaces")
                         (funcall then '(((name . "spaces/alice") (spaceType . "DIRECT_MESSAGE"))
                                         ((name . "spaces/bob") (spaceType . "DIRECT_MESSAGE"))))
                       (push (cons path then) callbacks)))))
          (googlechat-list-refresh))
        ;; Receive the responses later, and in the opposite order.
        (dolist (person '("bob" "alice"))
          (funcall (cdr (assoc (format "/v1/spaces/%s/members" person) callbacks))
                   `(((member . ((name . "users/me") (displayName . "Me"))))
                     ((member . ((name . ,(concat "users/" person))
                                 (displayName . ,(capitalize person))))))))
        (should (equal (mapcar #'googlechat--space-label googlechat--spaces) '("Alice" "Bob")))
        (should (equal (googlechat--space-label googlechat--space) "Alice"))
        (should (string-prefix-p "*GChat: Alice*" (buffer-name)))
        (should (equal (buffer-substring-no-properties lui-input-marker (point-max)) "unsent draft"))))))

(ert-deftest googlechat-private-storage-and-client-import ()
  (googlechat-test--private
    (let ((source (expand-file-name "download.json" googlechat-directory)))
      (with-temp-file source
        (insert "{\"installed\":{\"client_id\":\"test-client\",\"client_secret\":\"test-secret\"}}"))
      (googlechat-import-client source)
      (should (equal (alist-get 'client_id (googlechat-auth--client)) "test-client"))
      (should (= #o600 (file-modes (googlechat-auth--file "client.json"))))
      (should (= #o700 (file-modes googlechat-directory))))
    (googlechat-auth--write "token.json" '((access_token . "first")))
    (googlechat-auth--write "token.json" '((access_token . "second")))
    (should (equal (alist-get 'access_token (googlechat-auth--read "token.json")) "second"))
    (googlechat-set-client " copied-id\n" " copied-secret\n")
    (should (equal (alist-get 'client_id (googlechat-auth--client)) "copied-id"))
    (should (equal (alist-get 'client_secret (googlechat-auth--client)) "copied-secret"))
    (should (= #o600 (file-modes (googlechat-auth--file "client.json"))))))

(ert-deftest googlechat-refresh-token-preserves-scope-and-refresh-token ()
  (googlechat-test--private
    (googlechat-auth--write "client.json" '((installed . ((client_id . "id") (client_secret . "secret")))))
    (setq googlechat-auth--token
          '((client_id . "id") (access_token . "old") (refresh_token . "keep")
            (expires_at . 0) (scope . "https://www.googleapis.com/auth/chat.messages")))
    (let ((calls 0))
      (cl-letf (((symbol-function 'oauth2-make-access-request)
                 (lambda (_url body)
                   (cl-incf calls)
                   (should (string-match-p "refresh_token=keep" body))
                   '((access_token . "new") (expires_in . 3600)))))
        (should (equal (googlechat-auth-token) "new"))
        (should (equal (googlechat-auth-token) "new"))
        (should (= calls 1))
        (should (equal (alist-get 'refresh_token googlechat-auth--token) "keep"))
        (should-not (googlechat-auth-read-only-p))
        (should (= #o600 (file-modes (googlechat-auth--file "token.json"))))))))

(defun googlechat-test--callback (port request)
  "Send a possibly chunked REQUEST to local callback PORT and return its response."
  (let ((response ""))
    (let ((client (make-network-process
                   :name "googlechat-test-http" :host "127.0.0.1" :service port
                   :family 'ipv4 :coding 'binary :noquery t
                   :filter (lambda (_process chunk) (setq response (concat response chunk))))))
      (unwind-protect
          (progn
            (dolist (chunk request)
              (process-send-string client chunk)
              (accept-process-output nil 0.03))
            (let ((deadline (+ (float-time) 2)))
              (while (and (process-live-p client) (< (float-time) deadline))
                (accept-process-output nil 0.03)))
            response)
        (when (process-live-p client) (delete-process client))))))

(ert-deftest googlechat-oauth-loopback-pkce-state-and-fragmentation ()
  (googlechat-test--private
    (googlechat-auth--write "client.json" '((installed . ((client_id . "id") (client_secret . "secret")))))
    (let (opened-url exchanged)
      (cl-letf (((symbol-function 'browse-url) (lambda (url &rest _) (setq opened-url url)))
                ((symbol-function 'googlechat-auth--exchange)
                 (lambda (pending code) (setq exchanged (list pending code)))))
        (googlechat-login t)
        (let* ((pending googlechat-auth--pending)
               (server (plist-get pending :server))
               (port (process-contact server :service))
               (state (plist-get pending :state))
               (params (url-parse-query-string (cadr (split-string opened-url "?"))))
               (verifier (plist-get pending :verifier)))
          (should (equal (process-contact server :host) "127.0.0.1"))
          (should (= (length verifier) 43))
          (should (equal (cadr (assoc "code_challenge_method" params)) "S256"))
          (should (equal (cadr (assoc "code_challenge" params))
                         (string-remove-suffix "=" (base64url-encode-string
                                                    (secure-hash 'sha256 verifier nil nil t)))))
          (should (string-match-p "403 Forbidden"
                                  (googlechat-test--callback
                                   port '("GET /oauth2/callback?state=wrong&code=bad HTTP/1.1\r\nHost: localhost\r\n\r\n"))))
          (should googlechat-auth--pending)
          (should-not exchanged)
          (should (string-match-p
                   "200 OK"
                   (googlechat-test--callback
                    port (list (concat "GET /oauth2/callback?state=" state "&code=a%2Bb HTTP/1.1\r\n")
                               "Host: localhost\r\n" "\r\n"))))
          (accept-process-output nil 0.03)
          (should (equal (cadr exchanged) "a+b"))
          (should-not googlechat-auth--pending)
          (should-not (process-live-p server)))))))

(ert-deftest googlechat-history-merges-preserve-draft-point-and-edits ()
  (googlechat-test--private
    (googlechat-test--room
      (buffer-enable-undo)
      (insert "unsent α\nsecond line")
      (let ((point-offset (- (point) lui-input-marker)))
        (googlechat--merge (list (googlechat-test--message 2)) t)
        (should (= (- (point) lui-input-marker) point-offset))
        (should (equal (buffer-substring-no-properties lui-input-marker (point-max)) "unsent α\nsecond line"))
        (googlechat--merge (list (googlechat-test--message 2)) t)
        (should (= 1 (hash-table-count googlechat--messages)))
        (googlechat--merge (list (googlechat-test--message 1)) t t)
        (googlechat--merge (list (googlechat-test--message 2 "edited text")) t)
        (should (= (- (point) lui-input-marker) point-offset))
        (should (= 2 (hash-table-count googlechat--messages)))
        (let ((text (buffer-substring-no-properties (point-min) lui-output-marker)))
          (should (string-match-p "message 1" text))
          (should (string-match-p "edited text" text))
          (should-not (string-match-p "message 2" text))
          (should (< (string-match "message 1" text) (string-match "edited text" text))))))))

(ert-deftest googlechat-message-hook-reports-only-new-incoming-messages ()
  (googlechat-test--private
    (googlechat-test--room
      (let* ((googlechat--self "users/me")
             (history (googlechat-test--message 1))
             (incoming (googlechat-test--message 2))
             (own (copy-tree (googlechat-test--message 3)))
             (deleted (googlechat-test--message 4))
             received
             (googlechat-message-received-hook
              (list (lambda (message)
                      (should (derived-mode-p 'googlechat-mode))
                      (should (gethash (alist-get 'name message) googlechat--messages))
                      (push message received)))))
        (setf (alist-get 'sender own) '((name . "users/me"))
              (alist-get 'deleteTime deleted) "2026-11-15T12:01:00Z")
        (googlechat--merge (list history) t)
        (googlechat--merge (list incoming own deleted))
        (googlechat--merge (list incoming))
        (googlechat--merge (list (googlechat-test--message 2 "edited")))
        (googlechat--merge (list (googlechat-test--message 0)) t t)
        (should (equal received (list incoming)))))))

(ert-deftest googlechat-message-hook-failure-does-not-interrupt-delivery ()
  (googlechat-test--private
    (googlechat-test--room
      (let ((googlechat--self "users/me")
            (googlechat-message-received-hook (list (lambda (_) (error "Notification failure"))))
            warnings)
        (cl-letf (((symbol-function 'display-warning)
                   (lambda (&rest args) (push args warnings))))
          (googlechat--merge (list (googlechat-test--message 1) (googlechat-test--message 2))))
        (should (= (hash-table-count googlechat--messages) 2))
        (should (= (length warnings) 2))))))

(ert-deftest googlechat-mixed-timestamp-precision-stays-chronological ()
  (googlechat-test--private
    (googlechat-test--room
      (let ((first (googlechat-test--message 1 "whole second"))
            (second (googlechat-test--message 2 "fractional second")))
        (setf (alist-get 'createTime second) "2026-11-15T12:00:01.001Z")
        (googlechat--merge (list second first) t)
        (let ((text (buffer-string)))
          (should (< (string-match "whole second" text) (string-match "fractional second" text))))))))

(ert-deftest googlechat-poll-fetches-a-gap-across-pages ()
  (googlechat-test--private
    (googlechat-test--room
      (setq googlechat--loaded t)
      (googlechat--merge (list (googlechat-test--message 1)) t)
      (let (requests)
        (cl-letf (((symbol-function 'googlechat--request)
                   (lambda (method path then &rest options)
                     (push (list method path then options) requests))))
          (googlechat-refresh)
          ;; Callbacks execute in a response buffer, not the chat buffer.
          (with-temp-buffer
            (funcall (nth 2 (car requests))
                     `((messages . ,(list (googlechat-test--message 4) (googlechat-test--message 3)))
                       (nextPageToken . "gap"))))
          (should (= 2 (length requests)))
          (should (equal (nth 1 (car requests)) "/v1/spaces/test/messages"))
          (should (equal (cdr (assoc "pageToken" (plist-get (nth 3 (car requests)) :params))) "gap"))
          (with-temp-buffer
            (funcall (nth 2 (car requests))
                     `((messages . ,(list (googlechat-test--message 2) (googlechat-test--message 1))))))
          (should (= 4 (hash-table-count googlechat--messages)))
          (should-not googlechat--busy)
          (should (timerp googlechat--timer)))))))

(ert-deftest googlechat-disconnect-does-not-restart-on-late-response ()
  (googlechat-test--private
    (googlechat-test--room
      (let (callback)
        (cl-letf (((symbol-function 'googlechat--request)
                   (lambda (_method _path then &rest _) (setq callback then))))
          (googlechat-refresh)
          (googlechat-disconnect)
          (funcall callback `((messages . ,(list (googlechat-test--message 1)))))
          (should-not googlechat--timer)
          (should (equal googlechat--status "Disconnected")))))))

(ert-deftest googlechat-failed-send-keeps-draft-and-success-clears-it ()
  (googlechat-test--private
    (googlechat-test--room
      (setq googlechat-auth--token '((scope . "https://www.googleapis.com/auth/chat.messages")))
      (insert "keep my draft")
      (let (sent then failed)
        (cl-letf (((symbol-function 'googlechat--request)
                   (lambda (_method _path success &rest options)
                     (setq sent (plist-get options :data) then success failed (plist-get options :else)))))
          (googlechat-send-input)
          (should (equal (alist-get 'text sent) "keep my draft"))
          (funcall failed "HTTP 403: example error")
          (should (equal (buffer-substring-no-properties lui-input-marker (point-max)) "keep my draft"))
          (should-not googlechat--sending)
          (googlechat-send-input)
          (funcall then (googlechat-test--message 1 "keep my draft"))
          (should (equal (buffer-substring-no-properties lui-input-marker (point-max)) ""))
          (should (= 1 (hash-table-count googlechat--messages))))))))

(ert-deftest googlechat-send-preserves-edits-made-while-request-is-in-flight ()
  (googlechat-test--private
    (googlechat-test--room
      (setq googlechat-auth--token '((scope . "https://www.googleapis.com/auth/chat.messages")))
      (insert "first")
      (let (callback)
        (cl-letf (((symbol-function 'googlechat--request)
                   (lambda (_method _path then &rest _) (setq callback then))))
          (googlechat-send-input)
          (insert " plus new work")
          (funcall callback (googlechat-test--message 1 "first"))
          (should (equal (buffer-substring-no-properties lui-input-marker (point-max))
                         "first plus new work")))))))

(ert-deftest googlechat-send-preserves-newlines-in-chat-syntax ()
  (dolist (text '("first\nsecond" "first\n\nsecond" "first\n\n\nsecond"
                  "first\n  indented\nlast\n"))
    (googlechat-test--private
      (googlechat-test--room
        (setq googlechat-auth--token '((scope . "https://www.googleapis.com/auth/chat.messages")))
        (googlechat--merge (list (googlechat-test--message 0 "older message")) t)
        (insert text)
        (goto-char (point-min))
        (cl-letf (((symbol-function 'googlechat-auth-token) (lambda (&optional _force) "test-token"))
                  ((symbol-function 'plz)
                   (lambda (method _url &rest options)
                     (should (eq method 'post))
                     (let ((body (json-parse-string (plist-get options :body) :object-type 'alist)))
                       (should (equal (alist-get 'text body) text))
                       (should (equal (alist-get 'markupSyntax body) "MARKUP_SYNTAX_CHAT"))
                       (funcall (plist-get options :then) (googlechat-test--message 1 text))))))
          (googlechat-send-draft)
          (should (equal (buffer-substring-no-properties lui-input-marker (point-max)) "")))))))

(ert-deftest googlechat-401-retries-once-with-same-message-id ()
  (let ((googlechat-auth--token '((access_token . "old"))) calls refreshes)
    (cl-letf (((symbol-function 'googlechat-auth-token)
               (lambda (&optional force)
                 (when force
                   (push t refreshes)
                   (setf (alist-get 'access_token googlechat-auth--token) "new"))
                 (alist-get 'access_token googlechat-auth--token)))
              ((symbol-function 'plz)
               (lambda (_method url &rest options)
                 (push (list url options) calls)
                 (if (= (length calls) 1)
                     (funcall (plist-get options :else)
                              (make-plz-error :response (make-plz-response :status 401)))
                   (funcall (plist-get options :then) 'ok)))))
      (let (result)
        (googlechat--request 'post "/v1/spaces/test/messages" (lambda (data) (setq result data))
                            :data '((text . "test")) :params '(("requestId" . "fixed-id")))
        (should (eq result 'ok))
        (should (= 2 (length calls)))
        (should (= 1 (length refreshes)))
        (should (equal (caar calls) (caadr calls)))
        (should (equal (cdr (assoc "Authorization" (plist-get (cadar calls) :headers))) "Bearer new"))))))

(ert-deftest googlechat-thread-send-and-read-only-guard ()
  (googlechat-test--room
    (setq googlechat--thread "spaces/test/threads/topic")
    (insert "reply")
    (let ((googlechat-auth--token '((scope . "https://www.googleapis.com/auth/chat.messages.readonly"))))
      (should-error (googlechat-send-input) :type 'user-error)
      (should (equal (buffer-substring-no-properties lui-input-marker (point-max)) "reply")))
    (let ((googlechat-auth--token '((scope . "https://www.googleapis.com/auth/chat.messages"))))
      (cl-letf (((symbol-function 'googlechat--request)
                 (lambda (_method _path _then &rest options)
                   (should (equal (alist-get 'name (alist-get 'thread (plist-get options :data)))
                                  "spaces/test/threads/topic"))
                   (should (equal (cdr (assoc "messageReplyOption" (plist-get options :params)))
                                  "REPLY_MESSAGE_OR_FAIL")))))
        (googlechat-send-input)))))

(ert-deftest googlechat-file-upload-preserves-type-name-and-bytes ()
  (googlechat-test--private
    (dolist (case '(("résumé.pdf" . "application/pdf")
                    ("REPORT.PDF" . "application/pdf")
                    ("image.png" . "image/png")
                    ("unknown" . "application/octet-stream")))
      (let* ((name (car case))
             (file (expand-file-name name googlechat-directory))
             (bytes (concat "%PDF-1.7\n" (unibyte-string 0 128 255) "\r\n%%EOF\n"))
             (requests 0))
        (let ((coding-system-for-write 'no-conversion))
          (with-temp-file file
            (set-buffer-multibyte nil)
            (insert bytes)))
        (googlechat-test--room
          (setq googlechat-auth--token '((scope . "https://www.googleapis.com/auth/chat.messages")))
          (insert "unsent draft")
          (cl-letf (((symbol-function 'googlechat-auth-token) (lambda (&optional _force) "test-token"))
                    ((symbol-function 'plz)
                     (lambda (method url &rest options)
                       (cl-incf requests)
                       (should (eq method 'post))
                       (if (string-match-p "/attachments:upload?" url)
                           (let ((body (plist-get options :body)))
                             (should (eq (plist-get options :body-type) 'binary))
                             (should-not (multibyte-string-p body))
                             (should (string-match-p
                                      (regexp-quote
                                       (encode-coding-string (json-serialize `((filename . ,name))) 'utf-8))
                                      body))
                             (should (string-match-p
                                      (regexp-quote (concat "Content-Type: " (cdr case)
                                                           "\r\n\r\n" bytes "\r\n--")) body))
                             (funcall (plist-get options :then)
                                      '((attachmentDataRef . ((resourceName . "spaces/test/media/file"))))))
                         (let ((body (json-parse-string (plist-get options :body) :object-type 'alist
                                                        :array-type 'list)))
                           (should (equal (alist-get 'attachmentDataRef (car (alist-get 'attachment body)))
                                          '((resourceName . "spaces/test/media/file"))))
                           (funcall (plist-get options :then) (googlechat-test--message 1)))))))
            (googlechat-send-file file))
          (should (= requests 2))
          (should-not googlechat--sending)
          (should (equal (buffer-substring-no-properties lui-input-marker (point-max)) "unsent draft")))))))

(ert-deftest googlechat-download-action-keeps-its-filename-and-option-across-callback ()
  (require 'dired)
  (let* ((directory (make-temp-file "googlechat-action-test-" t))
         (default-directory directory)
         (googlechat-download-action nil)
         callback performed)
    (unwind-protect
        (dolist (action '(visit-directory visit-file custom nil))
          (let ((googlechat-download-action
                 (if (eq action 'custom)
                     (lambda (file) (setq performed (list 'custom file)))
                   action))
                (target (expand-file-name (format "%s.pdf" action) directory)))
            (cl-letf (((symbol-function 'read-file-name)
                       (lambda (&rest _) (file-name-nondirectory target)))
                      ((symbol-function 'googlechat--request)
                       (lambda (_method _path then &rest _) (setq callback then))))
              (googlechat--download
               '((contentName . "report.pdf")
                 (attachmentDataRef . ((resourceName . "spaces/test/media/file"))))))
            (setq performed nil)
            (with-temp-buffer
              (let ((default-directory "/")
                    (googlechat-download-action nil)
                    (temporary (make-temp-file "googlechat-action-bytes-")))
                (with-temp-file temporary (insert "file bytes"))
                (cl-letf (((symbol-function 'dired-jump)
                           (lambda (other-window file)
                             (should-not other-window)
                             (should (file-exists-p file))
                             (setq performed (list 'visit-directory file))))
                          ((symbol-function 'find-file)
                           (lambda (file &rest _)
                             (should (file-exists-p file))
                             (setq performed (list 'visit-file file)))))
                  (funcall callback temporary))
                (should-not (file-exists-p temporary))))
            (should (file-exists-p target))
            (should (equal performed (and action (list action target))))))
      (delete-directory directory t))))

(ert-deftest googlechat-attachment-uses-media-api-and-safe-basename ()
  (should (equal (googlechat--safe-filename '((contentName . "../../report.pdf"))) "report.pdf"))
  (should (equal (googlechat--safe-filename '((contentName . "C:\\other\\report.pdf"))) "report.pdf"))
  (let ((target (make-temp-name (expand-file-name "googlechat-download-" temporary-file-directory))))
    (unwind-protect
        (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) target))
                  ((symbol-function 'googlechat--request)
                   (lambda (method path then &rest options)
                     (should (eq method 'get))
                     (should (equal path "/v1/media/spaces/test/media/file"))
                     (should (equal (plist-get options :params) '(("alt" . "media"))))
                     (let ((temporary (make-temp-file "googlechat-bytes-")))
                       (with-temp-file temporary (insert "downloaded bytes"))
                       (funcall then temporary)))))
          (googlechat--download '((contentName . "report.pdf")
                                  (attachmentDataRef . ((resourceName . "spaces/test/media/file")))))
          (should (equal (with-temp-buffer (insert-file-contents target) (buffer-string)) "downloaded bytes")))
      (when (file-exists-p target) (delete-file target)))))

(provide 'googlechat-tests)
;;; googlechat-tests.el ends here
