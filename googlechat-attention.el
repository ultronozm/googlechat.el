;;; -*- lexical-binding: t; -*-
;;; googlechat-attention.el --- Google Chat unread indicator and navigation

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
;; Enable googlechat-attention-mode for a separate GC:n indicator.
;; googlechat-attention-jump visits the oldest unread chat; with a prefix
;; argument it offers all open chats, with unread chats first.

;;; Code:

(require 'googlechat)
(require 'tracking)
(require 'tab-bar)

(defcustom googlechat-attention-display-buffer-action
  '((display-buffer-reuse-window
     googlechat-attention--display-in-tab
     display-buffer-same-window))
  "Display action used when jumping to a Google Chat buffer.
Reuse an existing window or tab in this frame, otherwise use this window."
  :type 'sexp :group 'googlechat)

(defcustom googlechat-attention-before-jump-hook nil
  "Hook run with the target buffer before jumping to a chat.
Use this to activate a workspace before display and acknowledgment."
  :type 'hook :group 'googlechat)

(defvar googlechat-attention--pending nil
  "Chat buffers in order of their first unacknowledged activity.
Buffer identities keep pending state intact across conversation renaming.")

(defvar googlechat-attention-mode)

(defvar googlechat-attention--indicator "")
(put 'googlechat-attention--indicator 'risky-local-variable t)

(defvar googlechat-attention--indicator-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mode-line mouse-1] #'googlechat-attention-choose)
    (define-key map [tab-bar mouse-1] #'googlechat-attention-choose)
    map))

(defun googlechat-attention--chat-p (buffer)
  "Return non-nil if BUFFER is a live Google Chat buffer."
  (and (buffer-live-p buffer)
       (with-current-buffer buffer (derived-mode-p 'googlechat-mode))))

(defun googlechat-attention--tracked ()
  "Return Google Chat buffers from LUI's existing unread queue."
  (cl-remove-if-not #'googlechat-attention--chat-p
                    (mapcar #'get-buffer tracking-buffers)))

(defun googlechat-attention--tracking-status (original)
  "Render other modes' tracking entries, leaving chats to the GC:n badge.
Keep the underlying unread queue intact for LUI and shared navigation."
  (let ((tracking-buffers
         (cl-remove-if (lambda (name) (googlechat-attention--chat-p (get-buffer name)))
                       tracking-buffers)))
    (funcall original)))

(defun googlechat-attention--update ()
  "Cache the indicator string outside redisplay."
  (setq googlechat-attention--pending
        (cl-remove-if-not #'googlechat-attention--chat-p googlechat-attention--pending)
        googlechat-attention--indicator
        (if googlechat-attention--pending
            (propertize (format " GC:%d" (length googlechat-attention--pending))
                        'face 'mode-line-emphasis
                        'mouse-face 'mode-line-highlight
                        'help-echo "Google Chat: unread chat buffers.  Mouse-1: choose a chat"
                        'keymap googlechat-attention--indicator-map)
          ""))
  (force-mode-line-update t))

(defun googlechat-attention--added ()
  "Record new LUI activity in the current chat without changing its order."
  (when (and (derived-mode-p 'googlechat-mode)
             (not (memq (current-buffer) googlechat-attention--pending)))
    (setq googlechat-attention--pending
          (append googlechat-attention--pending (list (current-buffer))))
    (googlechat-attention--update)))

(defun googlechat-attention--removed ()
  "Forget acknowledged activity in the current buffer."
  (when (memq (current-buffer) googlechat-attention--pending)
    (setq googlechat-attention--pending
          (delq (current-buffer) googlechat-attention--pending))
    (googlechat-attention--update)))

(defun googlechat-attention-acknowledge (&optional buffer)
  "Clear the unread indicator for BUFFER, defaulting to the current buffer."
  (interactive)
  (with-current-buffer (or buffer (current-buffer))
    (unless (derived-mode-p 'googlechat-mode) (user-error "Choose a Google Chat buffer"))
    (tracking-remove-buffer (current-buffer))
    (googlechat-attention--removed)))

(defun googlechat-attention--acknowledge-selected ()
  "Acknowledge a pending chat when the user visits it."
  (let ((buffer (window-buffer (selected-window))))
    (when (memq buffer googlechat-attention--pending)
      (googlechat-attention-acknowledge buffer))))

(defun googlechat-attention--display-in-tab (buffer alist)
  "Reuse an existing tab displaying BUFFER, or let the next action run."
  (when (and tab-bar-mode (tab-bar-get-buffer-tab buffer (selected-frame)))
    (display-buffer-in-tab buffer
                           (cons (cons 'reusable-frames (selected-frame)) alist))))

;;;###autoload
(defun googlechat-attention-jump (&optional prompt)
  "Jump to the oldest unread Google Chat buffer.
With PROMPT (a prefix argument), choose from all open chat buffers,
ordered with unread chats first.  Visiting a chat acknowledges its activity."
  (interactive "P")
  (let* ((pending (if googlechat-attention-mode
                      (cl-remove-if-not #'googlechat-attention--chat-p
                                        googlechat-attention--pending)
                    (googlechat-attention--tracked)))
         (buffers (if prompt
                      (append pending (cl-set-difference
                                       (cl-remove-if-not #'googlechat-attention--chat-p (buffer-list))
                                       pending))
                    pending))
         (target
          (cond
           ((null buffers) nil)
           ((not prompt) (car buffers))
           (t
            (let* ((names (mapcar #'buffer-name buffers))
                   (table (lambda (string predicate action)
                            (if (eq action 'metadata)
                                (list 'metadata '(category . buffer)
                                      '(display-sort-function . identity)
                                      '(cycle-sort-function . identity)
                                      (cons 'annotation-function
                                            (lambda (name)
                                              (if (memq (get-buffer name) pending)
                                                  "  New messages" ""))))
                              (complete-with-action action names string predicate)))))
              (get-buffer (completing-read "Google Chat: " table nil t)))))))
    (if (not target)
        (message (if prompt "No open Google Chat buffers" "No Google Chat buffers with unread messages"))
      (run-hook-with-args 'googlechat-attention-before-jump-hook target)
      (pop-to-buffer target googlechat-attention-display-buffer-action)
      (googlechat-attention-acknowledge target))))

;;;###autoload
(defun googlechat-attention-choose ()
  "Choose from all open Google Chat buffers, with unread chats first."
  (interactive)
  (googlechat-attention-jump t))

;;;###autoload
(define-minor-mode googlechat-attention-mode
  "Show a separate GC:n indicator and track chats awaiting attention.
Uses LUI's activity hooks, with no sound or desktop popups.  Visiting a
chat clears its indicator.  Only open chat buffers currently receive messages."
  :global t :lighter nil :group 'googlechat
  (if googlechat-attention-mode
      (progn
        (setq googlechat-attention--pending (googlechat-attention--tracked))
        (add-hook 'tracking-buffer-added-hook #'googlechat-attention--added)
        (add-hook 'tracking-buffer-removed-hook #'googlechat-attention--removed)
        (add-hook 'kill-buffer-hook #'googlechat-attention--removed)
        (add-hook 'post-command-hook #'googlechat-attention--acknowledge-selected)
        (advice-add 'tracking-status :around #'googlechat-attention--tracking-status)
        (setq tracking-mode-line-buffers (tracking-status))
        (unless (memq 'googlechat-attention--indicator (default-value 'global-mode-string))
          (setq-default global-mode-string
                        (append (default-value 'global-mode-string)
                                '(googlechat-attention--indicator))))
        (googlechat-attention--update))
    (remove-hook 'tracking-buffer-added-hook #'googlechat-attention--added)
    (remove-hook 'tracking-buffer-removed-hook #'googlechat-attention--removed)
    (remove-hook 'kill-buffer-hook #'googlechat-attention--removed)
    (remove-hook 'post-command-hook #'googlechat-attention--acknowledge-selected)
    (advice-remove 'tracking-status #'googlechat-attention--tracking-status)
    (setq tracking-mode-line-buffers (tracking-status))
    (setq googlechat-attention--pending nil googlechat-attention--indicator "")
    (setq-default global-mode-string
                  (delq 'googlechat-attention--indicator (default-value 'global-mode-string)))
    (force-mode-line-update t)))

(provide 'googlechat-attention)
;;; googlechat-attention.el ends here
