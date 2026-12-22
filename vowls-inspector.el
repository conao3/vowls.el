;;; vowls-inspector.el --- Inspect LSP traffic  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; URL: https://github.com/conao3/vowls.el

;; This program is free software: you can redistribute it and/or modify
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

;; Enable `vowls-inspector-record-mode' to capture traffic, then run
;; `vowls-inspector' to inspect the recorded messages.

;;; Code:

(require 'button)
(require 'json)
(require 'ring)
(require 'subr-x)
(require 'vowls-server)

(defcustom vowls-inspector-message-limit 200
  "Maximum number of messages kept in the inspector.
The minimum is one.  Changes take effect on the next message."
  :type '(integer 1 nil)
  :group 'vowls
  :package-version '(vowls . "0.2.0"))

(defvar vowls-inspector--messages nil
  "Ring of recent messages, newest first.")

(defvar-local vowls-inspector--filter ""
  "Text to match against the inspector's messages.")

(cl-defun vowls-inspector--record (connection origin &key json kind message &allow-other-keys)
  "Capture a wire MESSAGE of KIND from ORIGIN on CONNECTION using raw JSON.
Return nil so the other JSON-RPC event hooks can run."
  (when (and json kind (memq origin '(client server))
             (object-of-class-p connection 'vowls-server))
    (let ((limit (max 1 vowls-inspector-message-limit)))
      (if vowls-inspector--messages
          (unless (= limit (ring-size vowls-inspector--messages))
            (ring-resize vowls-inspector--messages limit))
        (setq vowls-inspector--messages (make-ring limit))))
    (ring-insert
     vowls-inspector--messages
     (cons (replace-regexp-in-string
            "[[:cntrl:]]" " "
            (format "%s  %-3s %-12s %s  %s%s"
                    (format-time-string "%H:%M:%S.%3N")
                    (if (eq origin 'client) "-->" "<--")
                    (if (eq kind 'reply) "response" kind)
                    (vowls-server-name connection)
                    (or (plist-get message :method) "")
                    (if-let* ((id (plist-get message :id))) (format " [%s]" id) "")))
           json)))
  nil)

;;;###autoload
(define-minor-mode vowls-inspector-record-mode
  "Record incoming and outgoing messages for all vowls servers.
Captured messages stay in memory after recording is turned off."
  :global t
  :group 'vowls
  (if vowls-inspector-record-mode
      (add-hook 'jsonrpc-event-hook #'vowls-inspector--record)
    (remove-hook 'jsonrpc-event-hook #'vowls-inspector--record))
  (when-let* ((buffer (get-buffer "*Vowls Inspector*")))
    (with-current-buffer buffer
      (when (derived-mode-p 'vowls-inspector-mode)
        (vowls-inspector--refresh)))))

(defun vowls-inspector--toggle (button)
  "Expand or collapse the JSON payload at BUTTON."
  (let ((inhibit-read-only t)
        (detail (button-get button 'vowls-inspector-detail))
        (heading (button-start button)))
    (save-excursion
      (if detail
          (progn
            (delete-region (overlay-start detail) (overlay-end detail))
            (button-put button 'vowls-inspector-detail nil))
        (goto-char heading)
        (forward-line 1)
        (let ((raw (or (button-get button 'vowls-inspector-json) ""))
              (start (point)))
          (insert
           (condition-case nil
               (with-temp-buffer
                 (insert raw)
                 (json-pretty-print-buffer)
                 (buffer-string))
             (error raw))
           "\n")
          (let ((overlay (make-overlay start (point))))
            (overlay-put overlay 'evaporate t)
            (button-put button 'vowls-inspector-detail overlay))))
      (put-text-property heading (1+ heading) 'display (if detail "+" "-")))))

(defun vowls-inspector--refresh (&rest _ignored)
  "Draw the messages that match the current filter."
  (let ((inhibit-read-only t)
        (case-fold-search t)
        (query (regexp-quote vowls-inspector--filter))
        (messages (and vowls-inspector--messages (ring-elements vowls-inspector--messages)))
        (shown 0))
    (erase-buffer)
    (dolist (entry messages)
      (when (or (string-match-p query (car entry))
                (string-match-p query (cdr entry)))
        (cl-incf shown)
        (insert-text-button (concat "+ " (car entry))
                            'action #'vowls-inspector--toggle
                            'follow-link t
                            'help-echo "Expand or collapse the JSON payload"
                            'vowls-inspector-json (cdr entry))
        (insert "\n")))
    (when (zerop shown)
      (insert (if messages
                  "No messages match the filter.\n"
                "No messages recorded. Enable M-x vowls-inspector-record-mode to capture traffic.\n")))
    (goto-char (point-min))
    (insert (format "%s · %d of %d messages%s\n\n"
                    (if vowls-inspector-record-mode "Recording" "Recording off")
                    shown (length messages)
                    (if (string-empty-p vowls-inspector--filter)
                        ""
                      (format " · Filter: %s" vowls-inspector--filter))))
    (goto-char (or (next-button (point-min)) (point-min)))))

(defun vowls-inspector-filter (query)
  "Show messages whose summary or JSON contains QUERY.
An empty query shows all messages."
  (interactive (list (read-string "Filter LSP messages: " vowls-inspector--filter)))
  (setq vowls-inspector--filter query)
  (vowls-inspector--refresh))

(defun vowls-inspector-clear ()
  "Discard all captured messages and refresh the inspector."
  (interactive)
  (setq vowls-inspector--messages nil)
  (vowls-inspector--refresh))

(defvar-keymap vowls-inspector-mode-map
  :doc "Keymap for the LSP traffic inspector."
  "RET" #'push-button
  "TAB" #'forward-button
  "<backtab>" #'backward-button
  "r" #'vowls-inspector-record-mode
  "s" #'vowls-inspector-filter
  "C" #'vowls-inspector-clear)

(define-derived-mode vowls-inspector-mode special-mode "Vowls Inspector"
  "Inspect recent LSP requests, responses, and notifications.
\\{vowls-inspector-mode-map}"
  (setq-local revert-buffer-function #'vowls-inspector--refresh)
  (setq-local header-line-format "RET Toggle JSON    r Record    s Filter    g Refresh    C Clear    q Close"))

;;;###autoload
(defun vowls-inspector ()
  "Show the LSP traffic captured by `vowls-inspector-record-mode'."
  (interactive)
  (let ((buffer (get-buffer-create "*Vowls Inspector*")))
    (with-current-buffer buffer
      (unless (derived-mode-p 'vowls-inspector-mode)
        (vowls-inspector-mode))
      (vowls-inspector--refresh))
    (pop-to-buffer-same-window buffer)))

(provide 'vowls-inspector)

;;; vowls-inspector.el ends here
