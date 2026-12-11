;;; googlechat.el --- Google Chat with a native LUI interface  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Paul D. Nelson

;; Author: Paul D. Nelson <ultrono@gmail.com>
;; Maintainer: Paul D. Nelson <ultrono@gmail.com>
;; Version: 0.1
;; URL: https://github.com/ultronozm/googlechat.el
;; Package-Requires: ((emacs "29.1") (circe "2.14") (oauth2 "0.19") (plz "0.9") (transient "0.8"))
;; Keywords: comm, applications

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

;; A Google Chat client that talks to the official Chat API directly;
;; no Matrix homeserver or bridge is needed.
;;
;; Run `googlechat-setup' once for instructions on creating a Google
;; OAuth client of type "Desktop app", then `googlechat-login' to
;; authorize, and `googlechat' to list conversations.  Chat buffers use
;; LUI (from Circe): C-c C-c sends, C-j inserts a newline, C-c C-r
;; replies in a thread, C-c C-f uploads a file, C-c C-d downloads one,
;; and C-c C-m opens a Transient menu of all commands.
;;
;; Open chat buffers poll the API; `googlechat-disconnect' stops
;; polling.  See googlechat-attention.el for an unread indicator.

;;; Code:

(require 'cl-lib)
(require 'button)
(require 'easymenu)
(require 'json)
(require 'lui)
(require 'plz)
(require 'parse-time)
(require 'subr-x)
(require 'tabulated-list)
(require 'googlechat-auth)

(declare-function googlechat-transient "googlechat-transient")
(declare-function mailcap-file-name-to-mime-type "mailcap")
(declare-function dired-jump "dired" (&optional other-window file-name))

(autoload 'googlechat-attention-jump "googlechat-attention" nil t)
(autoload 'googlechat-attention-choose "googlechat-attention" nil t)
(autoload 'googlechat-attention-mode "googlechat-attention" nil t)

(defcustom googlechat-poll-interval 2
  "Seconds between refreshes of open conversations.
Errors increase the delay, up to two minutes.  Killing a buffer stops its poll."
  :type 'number :group 'googlechat)

(defcustom googlechat-page-size 50
  "Number of messages per history request."
  :type 'integer :group 'googlechat)

(defcustom googlechat-download-action nil
  "Action after successfully saving a downloaded attachment.
Nil does nothing.  The symbol visit-file visits the saved file in Emacs;
visit-directory reveals it in Dired.  A function receives the absolute
filename.  The action runs without an additional confirmation prompt.
Drive attachments open in the browser and do not use this option."
  :type '(choice (const :tag "Do nothing" nil)
                 (const :tag "Visit file in Emacs" visit-file)
                 (const :tag "Reveal file in Dired" visit-directory)
                 (function :tag "Custom function"))
  :group 'googlechat)

(defcustom googlechat-message-received-hook nil
  "Hook called with each new incoming message, a Chat API alist.
Functions run in the conversation buffer after insertion.  Initial and older
history, duplicate messages, edits, deletions, and messages from the signed-in
user do not run this hook.  Use it for notifications or other integrations.
Only open conversations are polled.  Notification functions can decide
whether to suppress alerts for visible buffers."
  :type 'hook :group 'googlechat)

(defvar googlechat--spaces nil)
(defvar googlechat--users (make-hash-table :test #'equal))
(defvar googlechat--self nil)
(defvar googlechat--preferences nil)
(defvar googlechat--preferences-loaded nil)
(defvar googlechat--list-busy nil)
(defvar-local googlechat--space nil)
(defvar-local googlechat--thread nil)
(defvar-local googlechat--messages nil)
(defvar-local googlechat--older-token nil)
(defvar-local googlechat--timer nil)
(defvar-local googlechat--busy nil)
(defvar-local googlechat--sending nil)
(defvar-local googlechat--loaded nil)
(defvar-local googlechat--status "Loading…")
(defvar-local googlechat--retry-delay 0)
(defvar-local googlechat--connected t)

(defun googlechat--json ()
  "Parse a JSON response, including an empty response body."
  (unless (= (point-min) (point-max))
    (json-parse-buffer :object-type 'alist :array-type 'list
                       :null-object nil :false-object nil)))

(defun googlechat--query (params)
  "Encode non-nil query PARAMS."
  (url-build-query-string
   (cl-loop for (key . value) in params when value
            collect (list key (format "%s" value)))))

(defun googlechat--error (err)
  "Return a short, useful description of transport or API ERR."
  (if (not (plz-error-p err))
      (if (stringp err) err (error-message-string err))
    (let* ((response (plz-error-response err))
           (status (and response (plz-response-status response)))
           (body (and response (plz-response-body response)))
           (data (and (stringp body)
                      (ignore-errors (json-parse-string body :object-type 'alist))))
           (api-error (alist-get 'error data))
           (text (or (and (listp api-error) (alist-get 'message api-error))
                     (plz-error-message err) "Network request failed")))
      (format "%s%s" (if status (format "HTTP %s: " status) "")
              (truncate-string-to-width text 350 nil nil "…")))))

(cl-defun googlechat--request (method path then &key params data (as #'googlechat--json)
                                     (else (lambda (err) (message "Google Chat: %s" err)))
                                     body body-type content-type retry)
  "Request METHOD at Chat API PATH, calling THEN on success.
PARAMS and DATA are query parameters and JSON data.  AS selects the plz
response type.  ELSE receives an error string.  BODY, BODY-TYPE and
CONTENT-TYPE support file uploads.  RETRY prevents a second 401 retry."
  (condition-case err
      (let* ((token (googlechat-auth-token))
             (query (googlechat--query params))
             (url (concat "https://chat.googleapis.com" path
                          (unless (string-empty-p query) (concat "?" query)))))
        (plz method url
          :headers `(("Authorization" . ,(concat "Bearer " token))
                     ("Content-Type" . ,(or content-type "application/json; charset=utf-8")))
          :body (or body (and data (json-serialize data)))
          :body-type (or body-type 'text) :as as :timeout 45 :noquery t
          :then then
          :else
          (lambda (failure)
            (if (and (not retry) (plz-error-response failure)
                     (= 401 (plz-response-status (plz-error-response failure))))
                (condition-case refresh-error
                    (progn
                      ;; A concurrent request may already have refreshed it.
                      (when (equal token (alist-get 'access_token googlechat-auth--token))
                        (googlechat-auth-token t))
                      (googlechat--request
                       method path then :params params :data data :as as :else else
                       :body body :body-type body-type :content-type content-type :retry t))
                  (error (funcall else (error-message-string refresh-error))))
              (funcall else (googlechat--error failure))))))
    (error (funcall else (error-message-string err)))))

(defun googlechat--collect (path key params then else &optional accumulated)
  "Collect all pages at PATH under KEY with PARAMS, then call THEN.
ELSE receives an error string; ACCUMULATED contains previous pages."
  (googlechat--request
   'get path
   (lambda (data)
     (let ((items (append accumulated (alist-get key data))))
       (if-let* ((next (alist-get 'nextPageToken data)))
           (googlechat--collect path key
                                (cons (cons "pageToken" next)
                                      (assoc-delete-all "pageToken" params))
                                then else items)
         (funcall then items))))
   :params params :else else))

(defun googlechat--preferences ()
  "Load local conversation preferences once."
  (unless googlechat--preferences-loaded
    (setq googlechat--preferences (googlechat-auth--read "preferences.json")
          googlechat--preferences-loaded t))
  googlechat--preferences)

(defun googlechat--favorite-p (id)
  "Return non-nil when conversation ID is a favorite."
  (member id (alist-get 'favorites (googlechat--preferences))))

(defun googlechat--current-conversation ()
  "Return the current conversation, or nil when there is none."
  (or googlechat--space
      (and (derived-mode-p 'googlechat-list-mode)
           (cl-find (tabulated-list-get-id) googlechat--spaces
                    :key (lambda (space) (alist-get 'name space)) :test #'equal))))

(defun googlechat--writable-p ()
  "Return non-nil when the current chat can send another message."
  (and (derived-mode-p 'googlechat-mode)
       (not googlechat--sending) (not (googlechat-auth-read-only-p))))

(defun googlechat--draft-sendable-p ()
  "Return non-nil when the current draft is nonempty and can be sent."
  (and (googlechat--writable-p)
       (not (string-empty-p
             (string-trim (buffer-substring-no-properties lui-input-marker (point-max)))))))

(defun googlechat--remember-user (user)
  "Remember a display name from API USER."
  (when-let* ((id (alist-get 'name user))
              (label (or (alist-get 'displayName user) (alist-get 'email user))))
    (puthash id label googlechat--users)))

(defun googlechat--space-label (space)
  "Return a readable label for SPACE."
  (let* ((id (alist-get 'name space))
         (alias (alist-get (intern id) (alist-get 'aliases (googlechat--preferences))))
         (members (alist-get 'googlechat-members space)))
    (or alias (alist-get 'displayName space)
        (when members
          (string-join
           (cl-loop for user in members
                    for name = (alist-get 'name user)
                    unless (equal name googlechat--self)
                    collect (or (gethash name googlechat--users) name))
           ", "))
        id)))

(defvar googlechat-list-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map tabulated-list-mode-map)
    (define-key map (kbd "RET") #'googlechat-list-open)
    (define-key map (kbd "g") #'googlechat-list-refresh)
    (define-key map (kbd "f") #'googlechat-toggle-favorite)
    (define-key map (kbd "r") #'googlechat-rename-conversation)
    (define-key map (kbd "?") #'googlechat-menu)
    (define-key map (kbd "C-c C-m") #'googlechat-menu)
    map))

(define-derived-mode googlechat-list-mode tabulated-list-mode "Google-Chat"
  "Google Chat conversations.  RET opens, f favorites, r renames, g refreshes.
\\[googlechat-menu] opens the command menu.
\\{googlechat-list-mode-map}"
  (setq tabulated-list-format [("★" 2 nil) ("Conversation" 48 t) ("Type" 16 t)]
        tabulated-list-padding 1
        header-line-format "RET: open   f: favorite   r: local name   g: refresh")
  (add-hook 'tabulated-list-revert-hook #'googlechat-list-refresh nil t)
  (tabulated-list-init-header))

(defun googlechat--list-render ()
  "Update the conversation list, preserving its selection."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (derived-mode-p 'googlechat-mode)
        (when-let* ((space (cl-find (alist-get 'name googlechat--space) googlechat--spaces
                                    :key (lambda (s) (alist-get 'name s)) :test #'equal)))
          (setq googlechat--space space)
          (rename-buffer (format "*GChat: %s%s*" (googlechat--space-label space)
                                 (if googlechat--thread " / thread" "")) t)
          (force-mode-line-update)))))
  (when-let* ((buffer (get-buffer "*Google Chat*")))
    (with-current-buffer buffer
      (setq tabulated-list-entries
            (mapcar (lambda (space)
                      (let ((id (alist-get 'name space)))
                        (list id (vector (if (googlechat--favorite-p id) "★" "")
                                         (googlechat--space-label space)
                                         (or (alist-get 'spaceType space) "")))))
                    (sort (copy-sequence googlechat--spaces)
                          (lambda (a b)
                            (let ((fa (googlechat--favorite-p (alist-get 'name a)))
                                  (fb (googlechat--favorite-p (alist-get 'name b))))
                              (if (eq (not fa) (not fb))
                                  (string-lessp (googlechat--space-label a)
                                                (googlechat--space-label b))
                                fa))))))
      (tabulated-list-print t))))

(defun googlechat-list-refresh ()
  "Fetch all conversations and resolve names for unnamed DMs."
  (interactive)
  (unless googlechat--list-busy
    (setq googlechat--list-busy t)
    (googlechat--collect
     "/v1/spaces" 'spaces '(("pageSize" . 100))
     (lambda (spaces)
       (setq googlechat--list-busy nil
             googlechat--spaces
             ;; Allocate the member cell before callbacks capture the record.
             ;; Adding a new alist key later would only rebind the callback's
             ;; local variable, leaving the list entry unchanged.
             (mapcar (lambda (space) (cons (cons 'googlechat-members nil) space)) spaces))
       (googlechat--list-render)
       (dolist (space googlechat--spaces)
         (unless (alist-get 'displayName space)
           (googlechat--collect
            (concat "/v1/" (alist-get 'name space) "/members")
            'memberships '(("pageSize" . 100))
            (lambda (memberships)
              (let ((members (mapcar (lambda (m) (alist-get 'member m)) memberships)))
                (mapc #'googlechat--remember-user members)
                (setf (alist-get 'googlechat-members space) members)
                (googlechat--list-render)))
            (lambda (err) (message "Google Chat conversation names: %s" err)))))
       (message "Google Chat: %d conversations" (length spaces)))
     (lambda (err)
       (setq googlechat--list-busy nil)
       (message "Google Chat: %s" err)))))

(defun googlechat--list-space ()
  "Return the conversation at point in the list."
  (or (cl-find (tabulated-list-get-id) googlechat--spaces
               :key (lambda (s) (alist-get 'name s)) :test #'equal)
      (user-error "No conversation on this row")))

(defun googlechat-list-open ()
  "Open the conversation at point."
  (interactive)
  (googlechat--open (googlechat--list-space)))

(defun googlechat-toggle-favorite ()
  "Toggle the selected conversation as a local favorite."
  (interactive)
  (let* ((id (alist-get 'name (or googlechat--space (googlechat--list-space))))
         (favorites (alist-get 'favorites (googlechat--preferences))))
    (setf (alist-get 'favorites googlechat--preferences)
          (if (member id favorites) (delete id favorites) (cons id favorites)))
    ;; JSON arrays must be vectors when writing with json-serialize.
    (googlechat-auth--write
     "preferences.json"
     (cons (cons 'favorites (vconcat (alist-get 'favorites googlechat--preferences)))
           (assq-delete-all 'favorites (copy-tree googlechat--preferences))))
    (googlechat--list-render)))

(defun googlechat-rename-conversation (label)
  "Give the selected conversation a local LABEL.  Google is not modified."
  (interactive (list (read-string "Local conversation name (empty to reset): ")))
  (let* ((space (or googlechat--space (googlechat--list-space)))
         (id (intern (alist-get 'name space))))
    (googlechat--preferences)
    (setf (alist-get id (alist-get 'aliases googlechat--preferences))
          (unless (string-empty-p label) label))
    (googlechat-auth--write
     "preferences.json"
     (cons (cons 'favorites (vconcat (alist-get 'favorites googlechat--preferences)))
           (assq-delete-all 'favorites (copy-tree googlechat--preferences))))
    (googlechat--list-render)))

(defvar googlechat-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map lui-mode-map)
    (define-key map (kbd "RET") #'googlechat-send-input)
    (define-key map (kbd "C-c C-c") #'googlechat-send-draft)
    (define-key map (kbd "C-j") #'newline)
    (define-key map (kbd "C-c C-n") #'googlechat-refresh)
    (define-key map (kbd "C-c C-p") #'googlechat-load-older)
    (define-key map (kbd "C-c C-r") #'googlechat-reply)
    (define-key map (kbd "C-c C-d") #'googlechat-download-file)
    (define-key map (kbd "C-c C-f") #'googlechat-send-file)
    (define-key map (kbd "C-c C-o") #'googlechat-open-browser)
    (define-key map (kbd "C-c C-l") #'googlechat)
    (define-key map (kbd "C-c C-m") #'googlechat-menu)
    map))

(define-derived-mode googlechat-mode lui-mode "Google-Chat"
  "Google Chat conversation using LUI.
RET or C-c C-c sends; C-j inserts a newline.  C-c C-r replies to the
message at point in a thread.  C-c C-p loads older history.  C-c C-d
downloads a file, C-c C-f uploads, and C-c C-o opens the web conversation.
\\[googlechat-menu] opens the command menu.
\\{googlechat-mode-map}"
  (setq-local lui-input-function #'googlechat--send-text
              lui-fill-type nil
              lui-time-stamp-format "[%m-%d %H:%M] "
              lui-time-stamp-position 'left
              googlechat--messages (make-hash-table :test #'equal)
              header-line-format '(:eval (googlechat--header)))
  (visual-line-mode 1)
  (lui-set-prompt "> ")
  (goto-char (point-max))
  (add-hook 'kill-buffer-hook #'googlechat--cancel-poll nil t))

(easy-menu-define googlechat-menu-bar
  (list googlechat-mode-map googlechat-list-mode-map)
  "Google Chat menu."
  '("Google Chat"
    ["Command menu…" googlechat-menu t]
    "--"
    ["Send draft" googlechat-send-draft (googlechat--draft-sendable-p)]
    ["Send file…" googlechat-send-file (googlechat--writable-p)]
    ["Reply to message at point" googlechat-reply
     (alist-get 'thread (googlechat--message-at-point t))]
    ["Download file at point…" googlechat-download-file
     (alist-get 'attachment (googlechat--message-at-point t))]
    "--"
    ["Conversation list" googlechat t]
    ["Next unread chat" googlechat-attention-jump t]
    ["Choose chat…" googlechat-attention-choose t]
    ["Attention indicator" googlechat-attention-mode
     :style toggle :selected (bound-and-true-p googlechat-attention-mode)]
    ["Open conversation" googlechat-list-open
     :visible (derived-mode-p 'googlechat-list-mode)
     :active (googlechat--current-conversation)]
    ["Refresh messages" googlechat-refresh
     :visible (derived-mode-p 'googlechat-mode) :active (not googlechat--busy)]
    ["Refresh conversations" googlechat-list-refresh
     :visible (derived-mode-p 'googlechat-list-mode) :active (not googlechat--list-busy)]
    ["Load older messages" googlechat-load-older
     :visible (derived-mode-p 'googlechat-mode)
     :active (and googlechat--older-token (not googlechat--busy))]
    ["Open conversation in browser" googlechat-open-browser
     :visible (derived-mode-p 'googlechat-mode)]
    "--"
    ["Favorite" googlechat-toggle-favorite :style toggle
     :active (googlechat--current-conversation)
     :selected (googlechat--favorite-p (alist-get 'name (googlechat--current-conversation)))]
    ["Rename conversation locally…" googlechat-rename-conversation
     (googlechat--current-conversation)]
    "--"
    ["Sign in…" googlechat-login t]
    ["Setup instructions" googlechat-setup t]
    ["Stop polling" googlechat-disconnect t]
    "--"
    ["Mode help" describe-mode t]))

;;;###autoload
(defun googlechat-menu ()
  "Show the Google Chat command menu for the current buffer.
Message actions operate on the draft or on the message at point.
The Transient library is loaded only when this menu is used."
  (interactive)
  (require 'googlechat-transient)
  (googlechat-transient))

(defun googlechat--header ()
  "Return the current conversation header."
  (format " %s%s%s — %s%s"
          (googlechat--space-label googlechat--space)
          (if googlechat--thread " / thread" "")
          (if (googlechat-auth-read-only-p) " [read only]" "")
          googlechat--status (if googlechat--sending " · sending…" "")))

(defun googlechat--cancel-poll ()
  "Cancel this buffer's scheduled refresh."
  (when googlechat--timer (cancel-timer googlechat--timer))
  (setq googlechat--timer nil))

(defun googlechat--schedule ()
  "Schedule one refresh of the current conversation."
  (googlechat--cancel-poll)
  (when googlechat--connected
    (setq googlechat--timer
          (run-at-time (max googlechat-poll-interval googlechat--retry-delay)
                       nil #'googlechat--refresh-buffer (current-buffer)))))

(defun googlechat--open (space &optional thread)
  "Display a conversation for SPACE, optionally restricted to THREAD."
  (let* ((id (alist-get 'name space))
         (buffer (cl-find-if
                  (lambda (b)
                    (with-current-buffer b
                      (and (derived-mode-p 'googlechat-mode)
                           (equal id (alist-get 'name googlechat--space))
                           (equal thread googlechat--thread))))
                  (buffer-list))))
    (unless buffer
      (setq buffer (generate-new-buffer
                    (format "*GChat: %s%s*" (googlechat--space-label space)
                            (if thread " / thread" ""))))
      (with-current-buffer buffer
        (googlechat-mode)
        (setq googlechat--space space googlechat--thread thread)))
    (pop-to-buffer buffer)
    (googlechat--refresh-buffer buffer)))

(defun googlechat--message-at-point (&optional no-error)
  "Return the message at point, or signal an error unless NO-ERROR is non-nil."
  (or (and (derived-mode-p 'googlechat-mode)
           (gethash (get-text-property (point) 'googlechat-id) googlechat--messages))
      (unless no-error (user-error "Put point on a message first"))))

(defun googlechat--button (label action)
  "Return a clickable string LABEL that calls ACTION."
  (make-text-button label nil 'follow-link t
                    'action (lambda (_button) (funcall action))))

(defun googlechat--format-message (message)
  "Format an API MESSAGE with attachment actions."
  (let* ((sender (alist-get 'sender message))
         (user (alist-get 'name sender)))
    (googlechat--remember-user sender)
    (concat
     (propertize (or (gethash user googlechat--users) user "Unknown sender")
                 'face 'font-lock-function-name-face)
     (if (alist-get 'deleteTime message) "  [deleted]"
       (concat ": " (or (alist-get 'text message) "[non-text message]")))
     (when (and (alist-get 'lastUpdateTime message)
                (not (equal (alist-get 'lastUpdateTime message) (alist-get 'createTime message))))
       "  [edited]")
     (mapconcat
      (lambda (attachment)
        (concat "\n  " (googlechat--button
                          (format "[%s]" (or (alist-get 'contentName attachment) "attachment"))
                          (lambda () (googlechat--download attachment)))))
      (alist-get 'attachment message) ""))))

(defun googlechat--time-before-p (a b)
  "Return non-nil when RFC3339 timestamp A precedes B; nil is oldest.
Google timestamps can use different fractional-second precisions, so
string comparison alone does not give chronological order."
  (and b (or (not a)
             (time-less-p (parse-iso8601-time-string a t)
                          (parse-iso8601-time-string b t)))))

(defun googlechat--merge (messages &optional historical prepend)
  "Display MESSAGES once, replacing edited messages in place.
HISTORICAL suppresses activity tracking; PREPEND inserts older history.
Input, point, and the user's undo history are preserved by LUI."
  (let ((saved-output (and prepend (copy-marker lui-output-marker t))))
    (unwind-protect
        (progn
          (when prepend (set-marker lui-output-marker (point-min)))
          (dolist (message (sort (copy-sequence messages)
                                 (lambda (a b)
                                   (googlechat--time-before-p (alist-get 'createTime a)
                                                            (alist-get 'createTime b)))))
            (let* ((id (alist-get 'name message))
                   (old (gethash id googlechat--messages))
                   (lui-time-stamp-time
                    (ignore-errors (date-to-time (alist-get 'createTime message)))))
              (unless (equal old message)
                (puthash id message googlechat--messages)
                (if old
                    (lui-replace (googlechat--format-message message)
                                 (lambda () (equal (get-text-property (point) 'googlechat-id) id)))
                  (lui-insert-with-text-properties
                   (googlechat--format-message message)
                   'googlechat-id id
                   'not-tracked-p (or historical (alist-get 'deleteTime message)
                                      (equal (alist-get 'name (alist-get 'sender message))
                                             googlechat--self)))
                  (when (and (not historical)
                             (not (alist-get 'deleteTime message))
                             (not (equal (alist-get 'name (alist-get 'sender message))
                                         googlechat--self)))
                    (condition-case err
                        (run-hook-with-args 'googlechat-message-received-hook message)
                      (error (display-warning 'googlechat
                                              (format "Message hook failed: %s"
                                                      (error-message-string err)))))))))))
      (when saved-output
        (set-marker lui-output-marker saved-output)
        (set-marker saved-output nil)))))

(defun googlechat--refresh-buffer (buffer &optional older)
  "Refresh live chat BUFFER, or fetch its next OLDER history page."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (unless googlechat--busy
        (googlechat--cancel-poll)
        (setq googlechat--busy t googlechat--connected t)
        (let ((initial (not googlechat--loaded))
              (watermark nil)
              (messages nil)
              (path (concat "/v1/" (alist-get 'name googlechat--space) "/messages"))
              (params `(("pageSize" . ,googlechat-page-size)
                        ("orderBy" . "createTime DESC") ("showDeleted" . "true")
                        ("filter" . ,(when googlechat--thread
                                         (concat "thread.name = " googlechat--thread))))))
          (maphash (lambda (_id m)
                     (when (googlechat--time-before-p watermark (alist-get 'createTime m))
                       (setq watermark (alist-get 'createTime m))))
                   googlechat--messages)
          (when older (push (cons "pageToken" googlechat--older-token) params))
          (cl-labels
              ((failed
                (err)
                (when (buffer-live-p buffer)
                  (with-current-buffer buffer
                    (setq googlechat--busy nil googlechat--status err
                          googlechat--retry-delay
                          (min 120 (max 16 (* 2 googlechat--retry-delay))))
                    (force-mode-line-update)
                    (googlechat--schedule))))
               (received
                (data)
                (when (buffer-live-p buffer)
                  (let* ((page (alist-get 'messages data))
                         (next (alist-get 'nextPageToken data)))
                    (setq messages (append page messages))
                    ;; If more than a page arrived since our last poll, fetch
                    ;; through the old watermark before advancing it.
                    (if (and (not initial) (not older) next page
                             (cl-every
                              (lambda (m) (googlechat--time-before-p watermark (alist-get 'createTime m))) page))
                        (fetch (cons (cons "pageToken" next)
                                     (assoc-delete-all "pageToken" params)))
                      (with-current-buffer buffer
                        (googlechat--merge messages (or initial older) older)
                        (when (or initial older) (setq googlechat--older-token next))
                        (setq googlechat--loaded t googlechat--busy nil
                              googlechat--retry-delay 0
                              googlechat--status
                              (if googlechat--connected
                                  (format "%d messages · updated %s"
                                          (hash-table-count googlechat--messages)
                                          (format-time-string "%H:%M:%S"))
                                "Disconnected"))
                        (force-mode-line-update)
                        (googlechat--schedule))))))
               (fetch (query)
                      (googlechat--request
                       'get path
                       #'received :params query :else #'failed)))
            (fetch params)))))))

(defun googlechat-refresh ()
  "Refresh the current chat."
  (interactive)
  (googlechat--refresh-buffer (current-buffer)))

(defun googlechat-load-older ()
  "Load the next page of older messages."
  (interactive)
  (unless googlechat--older-token (user-error "No older history available"))
  (googlechat--refresh-buffer (current-buffer) t))

(defun googlechat-reply ()
  "Open the thread of the message at point and prepare a reply."
  (interactive)
  (let ((thread (alist-get 'name (alist-get 'thread (googlechat--message-at-point)))))
    (unless thread (user-error "This message has no thread"))
    (googlechat--open googlechat--space thread)
    (goto-char (point-max))))

(defun googlechat--request-id ()
  "Return a random UUID to make message creation safe to retry."
  (let ((hex (secure-hash 'sha256 (googlechat-auth--random))))
    (format "%s-%s-4%s-8%s-%s" (substring hex 0 8) (substring hex 8 12)
            (substring hex 13 16) (substring hex 17 20) (substring hex 20 32))))

(defun googlechat--send (data then)
  "Send message DATA from this buffer, then call THEN."
  (when (googlechat-auth-read-only-p)
    (user-error "This login is read only; run googlechat-login without a prefix to enable sending"))
  (when googlechat--sending (user-error "A message is still sending"))
  (let ((buffer (current-buffer))
        (params (list (cons "requestId" (googlechat--request-id)))))
    ;; Markdown treats a single newline as a soft break.  Select Chat's
    ;; normal syntax explicitly, independently of the project's default.
    (setf (alist-get 'markupSyntax data) "MARKUP_SYNTAX_CHAT")
    (when googlechat--thread
      (setf (alist-get 'thread data) `((name . ,googlechat--thread)))
      (push '("messageReplyOption" . "REPLY_MESSAGE_OR_FAIL") params))
    (setq googlechat--sending t)
    (force-mode-line-update)
    (googlechat--request
     'post (concat "/v1/" (alist-get 'name googlechat--space) "/messages")
     (lambda (message)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (setq googlechat--sending nil)
           (googlechat--merge (list message) t)
           (funcall then)
           (force-mode-line-update))))
     :data data :params params
     :else (lambda (err)
             (when (buffer-live-p buffer)
               (with-current-buffer buffer
                 (setq googlechat--sending nil googlechat--status err)
                 (force-mode-line-update)))
             (message "Google Chat send failed; draft retained: %s" err)))))

(defun googlechat--send-text (text)
  "Send TEXT, clearing the draft only after successful delivery."
  (unless (string-empty-p (string-trim text))
    (googlechat--send
     `((text . ,text))
     (lambda ()
       (lui-add-input text)
       (when (equal text (buffer-substring-no-properties lui-input-marker (point-max)))
         (delete-region lui-input-marker (point-max)))))))

(defun googlechat-send-input ()
  "Send the current draft, or activate a button at point.
The draft remains in place if delivery fails."
  (interactive)
  (cond
   ((button-at (point)) (push-button))
   ((< (point) lui-input-marker) (goto-char (point-max)))
   (t (googlechat-send-draft))))

(defun googlechat-send-draft ()
  "Send the current draft, even when point is on an older message."
  (interactive)
  (googlechat--send-text
   (buffer-substring-no-properties lui-input-marker (point-max))))

(defun googlechat--safe-filename (attachment)
  "Return a safe suggested basename for ATTACHMENT."
  (let ((name (file-name-nondirectory
               (string-replace "\\" "/" (or (alist-get 'contentName attachment) "attachment")))))
    (if (member name '("" "." "..")) "attachment"
      (replace-regexp-in-string "[[:cntrl:]]" "_" name))))

(defun googlechat--download (attachment)
  "Download an uploaded ATTACHMENT, or open a Drive file in the browser."
  (if-let* ((drive (alist-get 'driveDataRef attachment))
            (id (alist-get 'driveFileId drive)))
      (browse-url (concat "https://drive.google.com/file/d/" (url-hexify-string id) "/view"))
    (let* ((resource (alist-get 'resourceName (alist-get 'attachmentDataRef attachment)))
           (name (googlechat--safe-filename attachment)))
      (unless resource (user-error "This attachment has no downloadable media reference"))
      (let ((target (expand-file-name
                     (read-file-name "Save attachment: "
                                     (if (file-directory-p "~/Downloads/") "~/Downloads/" default-directory)
                                     nil nil name)))
            (action googlechat-download-action))
        (when (or (not (file-exists-p target)) (yes-or-no-p "Replace the existing file? "))
          (googlechat--request
           'get (concat "/v1/media/" (mapconcat #'url-hexify-string (split-string resource "/") "/"))
           (lambda (temporary)
             (unwind-protect
                 (progn
                   (rename-file temporary target t)
                   (message "Saved Google Chat attachment: %s" target)
                   (condition-case err
                       (pcase action
                         ('nil nil)
                         ('visit-file (find-file target))
                         ('visit-directory
                          (require 'dired)
                          (dired-jump nil target))
                         ((pred functionp) (funcall action target)))
                     (error (message "Attachment saved; download action failed: %s"
                                     (error-message-string err)))))
               (when (file-exists-p temporary) (delete-file temporary))))
           :params '(("alt" . "media")) :as 'file))))))

(defun googlechat-download-file ()
  "Choose and download an attachment from the message at point."
  (interactive)
  (let* ((attachments (alist-get 'attachment (googlechat--message-at-point)))
         (choices (cl-loop for a in attachments for index from 1
                           collect (cons (format "%d. %s" index (googlechat--safe-filename a)) a))))
    (unless choices (user-error "This message has no file attachments"))
    (googlechat--download
     (if (cdr choices) (cdr (assoc (completing-read "Attachment: " choices nil t) choices))
       (cdar choices)))))

(defun googlechat-send-file (file)
  "Upload FILE and send it to the current conversation or thread."
  (interactive "fAttach file: ")
  (when (googlechat-auth-read-only-p) (user-error "This login is read only"))
  (unless (file-regular-p file) (user-error "Choose a regular file"))
  (when (> (file-attribute-size (file-attributes file)) (* 200 1024 1024))
    (user-error "Google Chat limits attachments to 200 MB"))
  (when googlechat--sending (user-error "A message is still sending"))
  (require 'mailcap)
  (let* ((buffer (current-buffer))
         (space (alist-get 'name googlechat--space))
         (boundary (concat "emacs-googlechat-" (googlechat-auth--random)))
         (name (file-name-nondirectory file))
         (mime-type (or (mailcap-file-name-to-mime-type name) "application/octet-stream"))
         (body (with-temp-buffer
                 (set-buffer-multibyte nil)
                 (insert (format "--%s\r\nContent-Type: application/json; charset=UTF-8\r\n\r\n%s\r\n"
                                 boundary (encode-coding-string
                                           (json-serialize `((filename . ,name))) 'utf-8)))
                 (insert (format "--%s\r\nContent-Type: %s\r\n\r\n" boundary mime-type))
                 (insert-file-contents-literally file)
                 (goto-char (point-max))
                 (insert (format "\r\n--%s--\r\n" boundary))
                 (buffer-string))))
    (setq googlechat--sending t)
    (googlechat--request
     'post (concat "/upload/v1/" space "/attachments:upload")
     (lambda (data)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (setq googlechat--sending nil)
           (googlechat--send
            `((attachment . [((attachmentDataRef . ,(alist-get 'attachmentDataRef data))) ]))
            (lambda () (message "Google Chat file sent: %s" name))))))
     :params '(("uploadType" . "multipart")) :body body :body-type 'binary
     :content-type (concat "multipart/related; boundary=" boundary)
     :else (lambda (err)
             (when (buffer-live-p buffer)
               (with-current-buffer buffer (setq googlechat--sending nil)))
             (message "Google Chat upload failed: %s" err)))))

(defun googlechat-open-browser ()
  "Open the current conversation in Google Chat's web interface."
  (interactive)
  (browse-url (or (alist-get 'spaceUri googlechat--space)
                  (concat "https://chat.google.com/room/"
                          (url-hexify-string (string-remove-prefix
                                             "spaces/" (alist-get 'name googlechat--space)))))))

;;;###autoload
(defun googlechat-disconnect ()
  "Stop refreshing all Google Chat buffers.  Keep drafts and credentials."
  (interactive)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (derived-mode-p 'googlechat-mode)
        (googlechat--cancel-poll)
        (setq googlechat--connected nil googlechat--status "Disconnected")
        (force-mode-line-update))))
  (message "Google Chat polling stopped; refresh a buffer to reconnect"))

;;;###autoload
(defun googlechat-setup ()
  "Show Google OAuth setup instructions and import controls."
  (interactive)
  (let ((buffer (get-buffer-create "*Google Chat setup*")))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert "Google Chat in Emacs\n\n"
                "This client connects directly to Google's API using browser sign-in.\n\n"
                "One-time Google setup\n\n"
                "1. Select or create a Google Cloud project and enable Google Chat API.\n"
                "2. Configure Google Auth Platform (app name, contact, audience).\n"
                "   For a personal Gmail account, choose External and add yourself as a test user.\n"
                "3. Create an OAuth client with application type Desktop app. Download its JSON.\n"
                "4. Import that file below, then sign in. No cookies need to be copied.\n\n"
                "Sending additionally requires configuring the Chat app on the API's\n"
                "Configuration page. Set its name, avatar URL and description; disable\n"
                "interactive features for this user-authenticated client.\n"
                "Read-only access can be tested without that Chat app configuration.\n\n")
        (dolist (item '(("[Enable Google Chat API]" . "https://console.cloud.google.com/apis/library/chat.googleapis.com")
                        ("[Google Auth Platform setup]" . "https://console.cloud.google.com/auth/overview")
                        ("[Create Desktop app client]" . "https://console.cloud.google.com/auth/clients")
                        ("[Chat app configuration for sending]" . "https://console.cloud.google.com/apis/api/chat.googleapis.com/hangouts-chat")))
          (let ((url (cdr item)))
            (insert (googlechat--button (car item) (lambda () (browse-url url))) "\n")))
        (insert "\n" (googlechat--button "[Import client JSON]"
                                        (lambda () (call-interactively #'googlechat-import-client))) "\n"
                (googlechat--button "[Enter client ID and secret]"
                                   (lambda () (call-interactively #'googlechat-set-client))) "\n"
                (googlechat--button "[Sign in for reading and sending]" #'googlechat-login) "\n"
                (googlechat--button "[Sign in read only]" (lambda () (googlechat-login t))) "\n\n"
                "Credentials are private files under " (expand-file-name googlechat-directory) ".\n"
                "An encrypted client.json.gpg there takes precedence over client.json.\n"
                "Tokens and the client JSON are stored with mode 0600, outside your config repo.\n"
                "A Google project in Testing can expire its refresh token after seven days.\n"
                "Google or a Workspace administrator may restrict API access for an account.\n\n"
                "Once signed in: M-x googlechat opens conversations.\n"
                "RET opens a chat; f marks a favorite; r gives it a local name.\n"
                "In a chat: RET/C-c C-c sends; C-j inserts a newline; C-c C-r replies in a thread;\n"
                "C-c C-d downloads; C-c C-f uploads; C-c C-p loads older messages.\n")
        (goto-char (point-min))
        (special-mode)))
    (pop-to-buffer buffer)))

(defun googlechat--profile ()
  "Resolve the current user's identifier, without blocking the conversation list."
  (plz 'get "https://openidconnect.googleapis.com/v1/userinfo"
    :headers `(("Authorization" . ,(concat "Bearer " (googlechat-auth-token))))
    :as #'googlechat--json :timeout 20 :noquery t
    :then (lambda (data)
            (when-let* ((id (alist-get 'sub data)))
              (setq googlechat--self (concat "users/" id))
              (puthash googlechat--self (or (alist-get 'name data) "Me") googlechat--users)
              (googlechat--list-render)))
    :else (lambda (_err) nil)))

;;;###autoload
(defun googlechat ()
  "Open native Google Chat conversations, or the first-time setup screen."
  (interactive)
  (cond
   ((not (googlechat-auth-configured-p)) (googlechat-setup))
   ((not (file-exists-p (googlechat-auth--file "token.json"))) (googlechat-login))
   (t
    (googlechat-auth-token)
    (let ((buffer (get-buffer-create "*Google Chat*")))
      (with-current-buffer buffer
        (unless (derived-mode-p 'googlechat-list-mode) (googlechat-list-mode)))
      (pop-to-buffer buffer)
      (googlechat--list-render)
      (googlechat--profile)
      (googlechat-list-refresh)))))

(add-hook 'googlechat-auth-login-hook #'googlechat)

(provide 'googlechat)
;;; googlechat.el ends here
