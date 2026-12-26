;;; vowls-diagnostics.el --- Diagnostics of each server in Flymake  -*- lexical-binding: t; -*-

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

;; Each server of a buffer gets its own Flymake backend, so the
;; diagnostics of one server never replace those of another.  Pushed
;; diagnostics (`textDocument/publishDiagnostics') are kept per server
;; and reported when Flymake asks; when several notifications for the
;; same document are queued, only the last one is processed.  Servers
;; that only support pull diagnostics are asked with
;; `textDocument/diagnostic' each time Flymake runs the backend.

;;; Code:

(require 'cl-lib)
(require 'flymake)
(require 'vowls-route)

(defvar-local vowls--diagnostics nil
  "Alist of (SERVER . DIAGNOSTICS): the latest LSP diagnostics of each server.")

(defvar-local vowls--flymake-reporters nil
  "Alist of (SERVER . REPORT-FN) given by Flymake to the backend of each server.")

(defvar-local vowls--flymake-backends nil
  "Alist of (SERVER . BACKEND) of the Flymake backends of the current buffer.")

(defvar-local vowls--pull-tokens nil
  "Alist of (SERVER . TOKEN) of the pull diagnostics requests in flight.")

(defvar-local vowls--pull-result-ids nil
  "Alist of (SERVER . RESULT-ID) from the latest pull diagnostics responses.")

(defvar vowls--pushing-servers (make-hash-table :test #'eq :weakness 'key)
  "Servers that pushed diagnostics; they are not asked for them.")

(defvar vowls--pending-diagnostics (make-hash-table :test #'equal)
  "Map (SERVER . URI) to the params of the latest diagnostics not processed yet.")

(defvar vowls--diagnostics-timer nil)

(defun vowls--diagnostic-to-flymake (diag server)
  "Return the Flymake diagnostic of the LSP DIAG from SERVER."
  (let* ((region (vowls-lsp-range-to-region (plist-get diag :range) server))
         (beg (car region))
         (end (cdr region))
         (code (plist-get diag :code))
         (source (plist-get diag :source))
         (message (concat (plist-get diag :message)
                          (when (or code source)
                            (format " [%s]" (string-join
                                             (delq nil (list source (and code (format "%s" code))))
                                             " "))))))
    (when (= beg end)
      (save-excursion
        (goto-char beg)
        (cond
         ((and (eolp) (> beg (line-beginning-position)))
          (setq beg (1- beg)))
         ((< end (point-max))
          (setq end (1+ end)))
         ((> beg (point-min))
          (setq beg (1- beg))))))
    (flymake-make-diagnostic (current-buffer) beg end
                             (pcase (plist-get diag :severity)
                               (1 :error) (2 :warning) (_ :note))
                             message)))

(defun vowls--report-diagnostics (server)
  "Report the diagnostics of SERVER in the current buffer to Flymake."
  (when-let* ((report (alist-get server vowls--flymake-reporters)))
    (save-restriction
      (widen)
      (funcall report
               (mapcar (lambda (d) (vowls--diagnostic-to-flymake d server))
                       (alist-get server vowls--diagnostics))
               :region (cons (point-min) (point-max))))))

(defun vowls--diagnostics-enabled-p (server)
  "Return non-nil if SERVER is allowed to provide diagnostics."
  (let ((features (vowls-server-features server)))
    (or (null features) (memq :diagnostics features))))

(defvar vowls--flymake-backend-names (make-hash-table :test #'eq :weakness 'key)
  "Map servers to the symbols naming their Flymake backends.")

(defvar vowls--flymake-backend-counter 0
  "Counter for naming Flymake backends.")

(defun vowls--make-flymake-backend (server)
  "Return a Flymake backend reporting the diagnostics of SERVER.
The backend is a symbol, because Flymake writes its backends into
its log messages, and printing a closure would print SERVER.
It runs no code of the buffer, so Flymake may run it in untrusted
files too."
  (or (gethash server vowls--flymake-backend-names)
      (let ((name (make-symbol (format "vowls-flymake-backend-%d"
                                       (cl-incf vowls--flymake-backend-counter)))))
        (defalias name (vowls--flymake-backend-function server)
          (format "Report the diagnostics of %s to Flymake." (vowls-server-name server)))
        (function-put name 'flymake-always-safe t)
        (puthash server name vowls--flymake-backend-names))))

(defun vowls--flymake-run-backend (orig backend &rest args)
  "Call ORIG, `flymake--run-backend', with BACKEND and ARGS.
Flymake looks at the file to learn whether it is trusted before it
runs any backend, which would wait for a remote host each time.
This is advice that `vowls--diagnostics-setup' adds for the first
remote file."
  (if (and buffer-file-name (file-remote-p buffer-file-name)
           (rassq backend vowls--flymake-backends))
      (let ((untrusted-content t)) (apply orig backend args))
    (apply orig backend args)))

(defun vowls--flymake-backend-function (server)
  "Return the function of the Flymake backend of SERVER."
  (lambda (report-fn &rest _)
    (setf (alist-get server vowls--flymake-reporters) report-fn)
    (if (and (vowls-server-ready-p server)
             (vowls-server-capable-p server :diagnosticProvider)
             (not (gethash server vowls--pushing-servers)))
        (vowls--pull-diagnostics server)
      (if (assq server vowls--diagnostics)
          (vowls--report-diagnostics server)
        (funcall report-fn nil)))))

(defun vowls--pull-diagnostics (server)
  "Ask SERVER for the diagnostics of the current buffer and report them."
  (let ((buffer (current-buffer))
        (version vowls--version)
        (identifier (vowls-server-capable server :diagnosticProvider :identifier))
        (prev-id (alist-get server vowls--pull-result-ids))
        (token (vowls-token-create)))
    (vowls-token-cancel (alist-get server vowls--pull-tokens))
    (setf (alist-get server vowls--pull-tokens) token)
    (vowls-ignore-cancelled
     (vow-then (vowls-request server :textDocument/diagnostic
                              (append (list :textDocument (vowls-text-document))
                                      (when identifier (list :identifier identifier))
                                      (when (and (stringp prev-id)
                                                 (not (string-empty-p prev-id)))
                                        (list :previousResultId prev-id)))
                              :token token)
               (lambda (report)
                 (when (buffer-live-p buffer)
                   (with-current-buffer buffer
                     (when (eq token (alist-get server vowls--pull-tokens))
                       (setf (alist-get server vowls--pull-tokens nil 'remove) nil)
                       (when (= version vowls--version)
                         (if-let* ((result-id (plist-get report :resultId)))
                             (setf (alist-get server vowls--pull-result-ids) result-id)
                           (unless (equal (plist-get report :kind) "unchanged")
                             (setf (alist-get server vowls--pull-result-ids nil 'remove) nil)))
                         (unless (equal (plist-get report :kind) "unchanged")
                           (setf (alist-get server vowls--diagnostics)
                                 (append (plist-get report :items) nil)))
                         (vowls--report-diagnostics server))))))
               (lambda (reason)
                 ;; A server that dropped the request while it indexed is asked again.
                 (if (and (eq (car-safe reason) 'vowls-server-error)
                          (vowls-cancelled-p reason))
                     (if (and (buffer-live-p buffer)
                              (with-current-buffer buffer (= version vowls--version)))
                         (run-at-time
                          1 nil
                          (lambda ()
                            (when (buffer-live-p buffer)
                              (with-current-buffer buffer
                                (when (eq token (alist-get server vowls--pull-tokens))
                                  (if (and (= version vowls--version)
                                           (vowls-server-ready-p server))
                                      (vowls--pull-diagnostics server)
                                    (setf (alist-get server vowls--pull-tokens nil 'remove)
                                          nil)))))))
                       (when (buffer-live-p buffer)
                         (with-current-buffer buffer
                           (when (eq token (alist-get server vowls--pull-tokens))
                             (setf (alist-get server vowls--pull-tokens nil 'remove) nil)))))
                   (when (buffer-live-p buffer)
                     (with-current-buffer buffer
                       (when (eq token (alist-get server vowls--pull-tokens))
                         (setf (alist-get server vowls--pull-tokens nil 'remove) nil))))
                   (vow-rejected reason)))))))

(defun vowls--process-pending-diagnostics ()
  "Process the latest queued diagnostics of each document."
  (setq vowls--diagnostics-timer nil)
  (let ((pending vowls--pending-diagnostics))
    (setq vowls--pending-diagnostics (make-hash-table :test #'equal))
    (maphash
     (lambda (key params)
       (let* ((server (car key))
              (buffer (vowls--file-buffer (vowls-uri-to-path (cdr key) server))))
         (when (and buffer (buffer-local-value 'vowls--servers buffer))
           (with-current-buffer buffer
             (let ((version (plist-get params :version)))
               (when (and (memq server vowls--servers)
                          (or (not (integerp version)) (>= version vowls--version)))
                 (puthash server t vowls--pushing-servers)
                 (vowls-token-cancel (alist-get server vowls--pull-tokens))
                 (setq vowls--pull-tokens (assq-delete-all server vowls--pull-tokens)
                       vowls--pull-result-ids (assq-delete-all server vowls--pull-result-ids))
                 (setf (alist-get server vowls--diagnostics)
                       (append (plist-get params :diagnostics) nil))
                 (vowls--report-diagnostics server)))))))
     pending)))

(defun vowls--diagnostics-notification (server method params)
  "Queue the diagnostics in PARAMS of METHOD from SERVER."
  (when (and (eq method 'textDocument/publishDiagnostics)
             (vowls--diagnostics-enabled-p server))
    (let* ((key (cons server (plist-get params :uri)))
           (version (plist-get params :version))
           (queued (plist-get (gethash key vowls--pending-diagnostics) :version)))
      (unless (and (integerp queued) (integerp version) (< version queued))
        (puthash key params vowls--pending-diagnostics)
        (unless vowls--diagnostics-timer
          (setq vowls--diagnostics-timer
                (run-at-time 0 nil #'vowls--process-pending-diagnostics)))))))

(defun vowls--diagnostics-event (server event _data)
  "Discard the diagnostics of SERVER when EVENT makes them stale."
  (pcase event
    ('vowls/exited
     (remhash server vowls--pushing-servers)
     (maphash (lambda (key _) (when (eq (car key) server)
                               (remhash key vowls--pending-diagnostics)))
              vowls--pending-diagnostics)
     (when-let* ((backend (gethash server vowls--flymake-backend-names)))
       (dolist (buffer (buffer-list))
         (with-current-buffer buffer
           (when (assq server vowls--flymake-backends)
             (vowls--remove-flymake-backend server backend))))
       (fmakunbound backend)
       (remhash server vowls--flymake-backend-names)))
    ('workspace/diagnostic/refresh
     (dolist (buffer (vowls-server-buffers server))
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (setq vowls--diagnostics (assq-delete-all server vowls--diagnostics)
                 vowls--pull-result-ids (assq-delete-all server vowls--pull-result-ids))
           (when (bound-and-true-p flymake-mode) (flymake-start))))))))

(add-hook 'vowls-server-notification-functions #'vowls--diagnostics-notification)
(add-hook 'vowls--server-event-functions #'vowls--diagnostics-event)

(defun vowls-diagnostics-unload-function ()
  "Undo the global changes of vowls-diagnostics for `unload-feature'."
  (advice-remove 'flymake--run-backend #'vowls--flymake-run-backend)
  (remove-hook 'vowls-server-notification-functions #'vowls--diagnostics-notification)
  (remove-hook 'vowls--server-event-functions #'vowls--diagnostics-event)
  nil)

(defun vowls--diagnostics-setup ()
  "Add a Flymake backend for each diagnostics server of the current buffer."
  (when (vowls--file-remote buffer-file-name)
    (advice-add 'flymake--run-backend :around #'vowls--flymake-run-backend))
  (dolist (server vowls--servers)
    (when (and (vowls--diagnostics-enabled-p server)
               (not (assq server vowls--flymake-backends)))
      (let ((backend (vowls--make-flymake-backend server)))
        (push (cons server backend) vowls--flymake-backends)
        (add-hook 'flymake-diagnostic-functions backend nil t)))))

(defun vowls--diagnostics-start (server &optional again)
  "Start SERVER's Flymake backend after the current document opens.
When AGAIN is non-nil, start it only if Flymake already started it
while SERVER was not ready; otherwise Flymake starts it later."
  (let ((buffer (current-buffer)))
    (vowls-server-when-ready
     server
     (lambda ()
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (when-let* ((backend (and flymake-mode (memq server vowls--opened)
                                     (or (not again)
                                         (alist-get server vowls--flymake-reporters))
                                     (alist-get server vowls--flymake-backends))))
             (flymake--run-backend backend))))))))

(defun vowls--remove-flymake-backend (server backend)
  "Remove BACKEND and diagnostics for SERVER from the current buffer."
  (remove-hook 'flymake-diagnostic-functions backend t)
  (vowls-token-cancel (alist-get server vowls--pull-tokens))
  (setq vowls--flymake-backends (assq-delete-all server vowls--flymake-backends)
        vowls--flymake-reporters (assq-delete-all server vowls--flymake-reporters)
        vowls--diagnostics (assq-delete-all server vowls--diagnostics)
        vowls--pull-tokens (assq-delete-all server vowls--pull-tokens)
        vowls--pull-result-ids (assq-delete-all server vowls--pull-result-ids))
  (when-let* ((state-table flymake--state)
              (state (gethash backend state-table)))
    (flymake--clear-state state)
    (remhash backend flymake--state)
    (setq flymake--mode-line-counter-cache nil)
    (cond
     ((fboundp 'flymake--update-all-eol-overlays)
      (when (bound-and-true-p flymake-inline-diagnostics)
        (flymake--update-all-eol-overlays)))
     ((fboundp 'flymake--update-eol-overlays)
      (with-suppressed-warnings ((obsolete flymake-show-diagnostics-at-end-of-line))
        (when flymake-show-diagnostics-at-end-of-line
          (flymake--update-eol-overlays)))))
    (flymake--update-diagnostics-listings (current-buffer))))

(defun vowls--diagnostics-teardown ()
  "Remove the Flymake backends of the current buffer."
  (dolist (entry (copy-sequence vowls--flymake-backends))
    (vowls--remove-flymake-backend (car entry) (cdr entry))))

(provide 'vowls-diagnostics)

;;; vowls-diagnostics.el ends here
