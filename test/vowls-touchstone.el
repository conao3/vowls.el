;;; vowls-touchstone.el --- Drive the Touchstone strict server  -*- lexical-binding: t; -*-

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

;; Run via `make check-protocol'.  Touchstone passes its record file and
;; probe flag to the server through the environment.

;;; Code:

(require 'vowls)

(defun vowls-touchstone--ensure ()
  "Connect with the client capabilities for the selected test mode."
  (if (equal (getenv "LSP_TOUCHSTONE_PROBE_UNDECLARED_REQUESTS") "true")
      (let ((capabilities (copy-tree (vowls--client-capabilities))))
        (cl-remf (plist-get capabilities :workspace) :configuration)
        (cl-remf (plist-get capabilities :workspace) :didChangeWatchedFiles)
        (cl-remf (plist-get capabilities :window) :workDoneProgress)
        (cl-letf (((symbol-function 'vowls--client-capabilities) (lambda () capabilities)))
                 (vowls-ensure)))
    (vowls-ensure)))

(defun vowls-touchstone--wait (predicate description)
  "Wait for PREDICATE or report that DESCRIPTION timed out."
  (let ((deadline (+ (float-time) 10)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (unless (funcall predicate)
      (error "Timed out waiting for %s" description))))

(defun vowls-touchstone--request (server method params)
  "Wait for SERVER to answer METHOD with PARAMS."
  (vow-wait (vowls-request server method params) 10))

(defun vowls-touchstone--check-record (saved-text)
  "Check server-request replies and the SAVED-TEXT in the wire record."
  (let (replies save)
    (with-temp-buffer
      (insert-file-contents (getenv "LSP_TOUCHSTONE_RECORD_FILE"))
      (while (not (eobp))
        (let* ((line (buffer-substring-no-properties (line-beginning-position) (line-end-position)))
               (entry (json-parse-string line :object-type 'plist))
               (method (plist-get entry :Method)))
          (when (equal (plist-get entry :Direction) "client-to-server")
            (cond
             ((equal (plist-get entry :Kind) "response")
              (push (cons method (json-parse-string (plist-get entry :Body) :object-type 'plist
                                                    :null-object :null))
                    replies))
             ((equal method "textDocument/didSave")
              (setq save (plist-get (json-parse-string (plist-get entry :Body) :object-type 'plist)
                                    :params))))))
        (forward-line 1)))
    (dolist (expected '(("window/workDoneProgress/create" . :null)
                        ("client/registerCapability" . :null)
                        ("workspace/configuration" . [(:answer 42 :second 43) 43])
                        ("workspace/applyEdit" . (:applied t))))
      (let ((reply (alist-get (car expected) replies nil nil #'equal)))
        (unless (equal (plist-get reply :result) (cdr expected))
          (error "Unexpected reply to %s: %S" (car expected) reply))))
    (cl-assert (equal (plist-get save :text) saved-text))))

(defun vowls-touchstone--run ()
  "Exercise the strict server and check the results in the visiting buffer."
  (let* ((dir (make-temp-file "vowls-touchstone-" t))
         (file (expand-file-name "main.rs" dir))
         (source "fn main() {\n    let s = \"日本😀\";\n    println!(\"{s}\");\n}\n")
         (typed "// typed in vowls 😀\n")
         (edited "// edited by lsp-touchstone 😀\n")
         (vowls-server-programs
          '(((prog-mode :language-id "rust") . ("lsp-touchstone" "server" "run-server"))))
         (vowls-workspace-configuration '(:lsp-touchstone (:answer 42 :second 43)))
         (project-find-functions nil)
         (coding-system-for-write 'utf-8-unix)
         (make-backup-files nil)
         buffer server progress)
    (unwind-protect
        (progn
          (with-temp-file file (insert source))
          (setq buffer (find-file-noselect file))
          (with-current-buffer buffer
            (prog-mode)
            (let ((vowls-server-notification-functions
                   (cons (lambda (s method params)
                           (when (and (eq s server) (eq method '$/progress))
                             (push (plist-get (plist-get params :value) :kind) progress)))
                         vowls-server-notification-functions)))
              (vowls-touchstone--ensure)
              (setq server (car vowls--servers))
              (vowls-touchstone--wait
               (lambda () (and (vowls-server-ready-p server) (memq server vowls--opened)))
               "initialize and didOpen")
              (vowls-touchstone--wait (lambda () (member "end" progress)) "work-done progress")
              (cl-assert (equal progress '("end" "report" "begin")))
              (goto-char (point-min))
              (search-forward "main")
              (backward-char 2)
              (cl-assert (plist-get (vowls-touchstone--request server :textDocument/hover
                                                               (vowls-position-params server))
                                    :contents))
              (cl-assert (not (seq-empty-p
                               (vowls-touchstone--request server :textDocument/definition
                                                          (vowls-position-params server)))))
              (search-forward "日本😀")
              (let* ((result (vowls-touchstone--request server :textDocument/completion
                                                        (vowls-position-params server)))
                     (item (seq-find (lambda (it) (equal (plist-get it :label) "touchstone_resolve"))
                                     (plist-get result :items))))
                (cl-assert item)
                (cl-assert (plist-get (vowls-touchstone--request server :completionItem/resolve item)
                                      :documentation)))
              (goto-char (point-max))
              (insert typed)
              (vowls-send-changes)
              (let ((action (seq-first
                             (vowls-touchstone--request
                              server :textDocument/codeAction
                              (vowls--code-action-params server (point) (point))))))
                (cl-assert (equal (plist-get (plist-get action :command) :command)
                                  "lsp-touchstone.applyEdit"))
                (let ((command (copy-sequence (plist-get action :command))))
                  (cl-remf command :arguments)
                  (vow-wait (vowls--run-code-action server (list :command command) nil) 10))
                (vow-wait (vowls--run-code-action server action (vowls--workspace-versions)) 10))
              (vowls-touchstone--wait (lambda () (string-prefix-p edited (buffer-string)))
                                      "workspace/applyEdit")
              (cl-assert (equal (buffer-string) (concat edited source typed)))
              (vowls-send-changes)
              (save-buffer)
              (vowls-shutdown server)
              (vowls-touchstone--wait (lambda () (eq (vowls-server-status server) 'exited))
                                      "shutdown and exit")
              (let ((process (vowls--server-process server)))
                (cl-assert (eq (process-status process) 'exit))
                (cl-assert (zerop (process-exit-status process))))
              (vowls-touchstone--check-record (concat edited source typed)))))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (set-buffer-modified-p nil)
          (kill-buffer buffer)))
      (when (and server (jsonrpc-running-p server))
        (delete-process (vowls--server-process server)))
      (delete-directory dir t))))

(vowls-touchstone--run)

;;; vowls-touchstone.el ends here
