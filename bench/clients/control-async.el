;;; control-async.el --- Positive control: Eglot with asynchronous references  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Naoya Yamashita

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

;; Eglot with the events buffer off, where M-? sends textDocument/references
;; with `jsonrpc-async-request' and shows the result when it arrives.  It
;; checks that the harness can tell a client that does not wait from one
;; that does: typing during the request must stay fast, and the number of
;; references must equal Eglot's.

;;; Code:

(load (expand-file-name "eglot" (file-name-directory load-file-name)) nil t)

(setq eglot-events-buffer-config '(:size 0 :format full))

(defun vowls-bench-control--request-references (server name buffer params)
  "Send the references request with PARAMS to SERVER and show the results.
NAME is the identifier shown in the results, BUFFER the source buffer.
rust-analyzer answers ContentModified or RequestCancelled when the
document changes during the request; send it again then."
  (jsonrpc-async-request
   server :textDocument/references params
   :success-fn
   (lambda (locations)
     (with-current-buffer buffer
       (let ((xrefs (eglot--collecting-xrefs (collect)
                      (mapc (lambda (location)
                              (eglot--dcase location
                                (((Location) uri range)
                                 (collect (eglot--xref-make-match name uri range)))))
                            locations))))
         (xref-show-xrefs (lambda () xrefs) nil))))
   :error-fn
   (lambda (err)
     (when (memq (plist-get err :code) '(-32801 -32800))
       (vowls-bench-control--request-references server name buffer params)))
   :timeout nil))

(defun vowls-bench-control-find-references ()
  "List the references of the symbol at point without waiting for them."
  (interactive)
  (vowls-bench-control--request-references
   (eglot--current-server-or-lose) (symbol-name (symbol-at-point)) (current-buffer)
   (append (eglot--TextDocumentPositionParams) '(:context (:includeDeclaration t)))))

(global-set-key (kbd "M-?") #'vowls-bench-control-find-references)

(setq vowls-bench-client-features
      (plist-put vowls-bench-client-features :references "async"))

;;; control-async.el ends here
