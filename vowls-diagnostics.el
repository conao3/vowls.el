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
        (if (eolp)
            (setq beg (max (point-min) (1- beg)))
          (setq end (1+ end)))))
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
                       (alist-get server vowls--diagnostics))))))

(defvar vowls--flymake-backend-names (make-hash-table :test #'eq :weakness 'key)
  "Map servers to the symbols naming their Flymake backends.")

(defun vowls--make-flymake-backend (server)
  "Return a Flymake backend reporting the diagnostics of SERVER.
The backend is a symbol, because Flymake writes its backends into
its log messages, and printing a closure would print SERVER.
It runs no code of the buffer, so Flymake may run it in untrusted
files too."
  (or (gethash server vowls--flymake-backend-names)
      (let ((name (intern (format "vowls-flymake-backend-%d"
                                  (hash-table-count vowls--flymake-backend-names)))))
        (while (fboundp name)
          (setq name (intern (format "%s+" name))))
        (defalias name (vowls--flymake-backend-function server)
          (format "Report the diagnostics of %s to Flymake." (vowls-server-name server)))
        (function-put name 'flymake-always-safe t)
        (puthash server name vowls--flymake-backend-names))))

(defun vowls--flymake-run-backend (orig backend &rest args)
  "Call ORIG, `flymake--run-backend', with BACKEND and ARGS.
Flymake looks at the file to learn whether it is trusted before it
runs any backend, which would wait for a remote host each time."
  (if (and buffer-file-name (file-remote-p buffer-file-name)
           (rassq backend vowls--flymake-backends))
      (let ((untrusted-content t)) (apply orig backend args))
    (apply orig backend args)))

(advice-add 'flymake--run-backend :around #'vowls--flymake-run-backend)

(defun vowls--flymake-backend-function (server)
  "Return the function of the Flymake backend of SERVER."
  (lambda (report-fn &rest _)
    (setf (alist-get server vowls--flymake-reporters) report-fn)
    (if (and (vowls-server-ready-p server)
             (vowls-server-capable-p server :diagnosticProvider)
             (not (gethash server vowls--pushing-servers)))
        (vowls--pull-diagnostics server)
      (when (assq server vowls--diagnostics)
        (vowls--report-diagnostics server)))))

(defun vowls--pull-diagnostics (server)
  "Ask SERVER for the diagnostics of the current buffer and report them."
  (let ((buffer (current-buffer))
        (version vowls--version)
        (token (vowls-token-create)))
    (vowls-token-cancel (alist-get server vowls--pull-tokens))
    (setf (alist-get server vowls--pull-tokens) token)
    (vowls-ignore-cancelled
     (vow-then (vowls-request server :textDocument/diagnostic
                              (list :textDocument (vowls-text-document))
                              :token token)
               (lambda (report)
                 (when (buffer-live-p buffer)
                   (with-current-buffer buffer
                     (when (= version vowls--version)
                       (setf (alist-get server vowls--pull-tokens nil 'remove) nil)
                       (unless (equal (plist-get report :kind) "unchanged")
                         (setf (alist-get server vowls--diagnostics)
                               (append (plist-get report :items) nil)))
                       (vowls--report-diagnostics server)))))
               (lambda (reason)
                 ;; A server that dropped the request while it indexed is asked again.
                 (if (and (eq (car-safe reason) 'vowls-server-error)
                          (vowls-cancelled-p reason))
                     (run-at-time
                      1 nil
                      (lambda ()
                        (when (and (buffer-live-p buffer) (vowls-server-ready-p server))
                          (with-current-buffer buffer
                            (when (and (= version vowls--version)
                                       (eq token (alist-get server vowls--pull-tokens)))
                              (vowls--pull-diagnostics server))))))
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
             (when (memq server vowls--servers)
               (setf (alist-get server vowls--diagnostics)
                     (append (plist-get params :diagnostics) nil))
               (vowls--report-diagnostics server))))))
     pending)))

(defun vowls--diagnostics-notification (server method params)
  "Queue the diagnostics in PARAMS of METHOD from SERVER."
  (pcase method
    ('textDocument/publishDiagnostics
     (puthash server t vowls--pushing-servers)
     (puthash (cons server (plist-get params :uri)) params vowls--pending-diagnostics)
     (unless vowls--diagnostics-timer
       (setq vowls--diagnostics-timer
             (run-at-time 0 nil #'vowls--process-pending-diagnostics))))
    ('workspace/diagnostic/refresh
     (dolist (buffer (vowls-server-buffers server))
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (setq vowls--diagnostics (assq-delete-all server vowls--diagnostics))
           (when (bound-and-true-p flymake-mode) (flymake-start))))))))

(add-hook 'vowls-server-notification-functions #'vowls--diagnostics-notification)

(defun vowls--diagnostics-setup ()
  "Add a Flymake backend for each server of the current buffer."
  (dolist (server vowls--servers)
    (unless (assq server vowls--flymake-backends)
      (let ((backend (vowls--make-flymake-backend server)))
        (push (cons server backend) vowls--flymake-backends)
        (add-hook 'flymake-diagnostic-functions backend nil t)))))

(defun vowls--diagnostics-teardown ()
  "Remove the Flymake backends of the current buffer."
  (dolist (entry vowls--flymake-backends)
    (remove-hook 'flymake-diagnostic-functions (cdr entry) t))
  (mapc (lambda (e) (vowls-token-cancel (cdr e))) vowls--pull-tokens)
  (setq vowls--flymake-backends nil vowls--flymake-reporters nil
        vowls--diagnostics nil vowls--pull-tokens nil))

(provide 'vowls-diagnostics)

;;; vowls-diagnostics.el ends here
