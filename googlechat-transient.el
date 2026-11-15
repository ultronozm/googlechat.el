;;; -*- lexical-binding: t; -*-
;;; googlechat-transient.el --- Command menu for Google Chat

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
;; Loaded on demand by googlechat-menu.  Suffixes use the existing chat
;; commands; context predicates keep unavailable actions visible but dim.

;;; Code:

(require 'googlechat)
(require 'transient)

(transient-define-prefix googlechat-transient ()
  "Google Chat commands for the current buffer."
  [["Messages" :if-derived googlechat-mode
    ("s" "Send draft" googlechat-send-draft
     :inapt-if-not googlechat--draft-sendable-p)
    ("f" "Send file…" googlechat-send-file :inapt-if-not googlechat--writable-p)
    ("r" "Reply at point" googlechat-reply
     :inapt-if-not (lambda () (alist-get 'thread (googlechat--message-at-point t))))
    ("d" "Download at point…" googlechat-download-file
     :inapt-if-not (lambda () (alist-get 'attachment (googlechat--message-at-point t))))]
   ["Navigation"
    ("l" "Conversation list" googlechat)
    ("n" "Next unread chat" googlechat-attention-jump)
    ("j" "Choose chat…" googlechat-attention-choose)
    ("g" "Refresh messages" googlechat-refresh :if-derived googlechat-mode)
    ("g" "Refresh list" googlechat-list-refresh :if-derived googlechat-list-mode)
    ("p" "Older messages" googlechat-load-older :if-derived googlechat-mode
     :inapt-if-not (lambda () (and googlechat--older-token (not googlechat--busy))))
    ("o" "Open in browser" googlechat-open-browser :if-derived googlechat-mode)]
   ["Conversation" :if (lambda () (derived-mode-p 'googlechat-mode 'googlechat-list-mode))
    ("RET" "Open conversation" googlechat-list-open :if-derived googlechat-list-mode
     :inapt-if-not googlechat--current-conversation)
    ("*" "Toggle favorite" googlechat-toggle-favorite :inapt-if-not googlechat--current-conversation)
    ("R" "Local name…" googlechat-rename-conversation :inapt-if-not googlechat--current-conversation)]]
  [["Connection"
    ("L" "Sign in…" googlechat-login)
    ("S" "Setup instructions" googlechat-setup)
    ("D" "Stop polling" googlechat-disconnect)]
   ["Help"
    ("h" "Mode help" describe-mode)
    ("q" "Close menu" transient-quit-one)]])

(provide 'googlechat-transient)
;;; googlechat-transient.el ends here
