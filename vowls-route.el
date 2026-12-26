;;; vowls-route.el --- Route features to the servers of a buffer  -*- lexical-binding: t; -*-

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

;; A buffer can have several servers.  For each feature, vowls asks
;; either every server that supports it and merges the answers, or the
;; one with the highest `:vowls-priority'.  A server is asked for a
;; feature only when it announced the capability and, when its contact
;; lists `:vowls-features', the feature is in that list.

;;; Code:

(require 'cl-lib)
(require 'vowls-server)
(require 'vowls-document)

(defconst vowls-feature-capabilities
  '((:completion . :completionProvider)
    (:diagnostics . t)
    (:hover . :hoverProvider)
    (:signature-help . :signatureHelpProvider)
    (:definition . :definitionProvider)
    (:type-definition . :typeDefinitionProvider)
    (:implementation . :implementationProvider)
    (:declaration . :declarationProvider)
    (:references . :referencesProvider)
    (:formatting . :documentFormattingProvider)
    (:range-formatting . :documentRangeFormattingProvider)
    (:on-type-formatting . :documentOnTypeFormattingProvider)
    (:rename . :renameProvider)
    (:code-actions . :codeActionProvider)
    (:semantic-tokens . :semanticTokensProvider)
    (:call-hierarchy . :callHierarchyProvider)
    (:type-hierarchy . :typeHierarchyProvider)
    (:code-lens . :codeLensProvider)
    (:document-link . :documentLinkProvider)
    (:inlay-hints . :inlayHintProvider)
    (:document-symbol . :documentSymbolProvider)
    (:document-highlight . :documentHighlightProvider)
    (:workspace-symbol . :workspaceSymbolProvider))
  "Alist of (FEATURE . CAPABILITY): the server capability each feature needs.
A capability of t means every server may provide the feature.")

(defconst vowls--single-server-features
  '(:formatting :range-formatting :on-type-formatting :rename :semantic-tokens
    :document-symbol :document-highlight)
  "Features asked of one server, the one with the highest priority.
The answers of all servers are merged for the others.")

(defun vowls-server-supports (server feature)
  "Return non-nil if SERVER is asked for FEATURE."
  (let ((capability (alist-get feature vowls-feature-capabilities))
        (allowed (vowls-server-features server)))
    (and (vowls-server-live-p server)
         (or (null allowed) (memq feature allowed))
         (or (eq capability t)
             (and capability (vowls-server-capable-p server capability))))))

(defun vowls-servers-for (feature)
  "Return the servers of the current buffer that are asked for FEATURE.
Servers that are still starting are included when they may support
it, so requests wait for them."
  (cl-remove-if-not
   (lambda (server)
     (if (vowls-server-ready-p server)
         (vowls-server-supports server feature)
       (let ((allowed (vowls-server-features server)))
         (and (assq feature vowls-feature-capabilities)
              (vowls-server-live-p server) (or (null allowed) (memq feature allowed))))))
   vowls--servers))

(defun vowls-server-for (feature)
  "Return the server of the current buffer with the highest priority for FEATURE."
  (car (cl-remove-if-not (lambda (s) (and (vowls-server-ready-p s) (vowls-server-supports s feature)))
                         vowls--servers)))

(defun vowls--feature-route (feature)
  "Return the servers of the current buffer that answer FEATURE now."
  (let ((servers (cl-remove-if-not
                  (lambda (server)
                    (and (vowls-server-ready-p server) (vowls-server-supports server feature)))
                  vowls--servers)))
    (if (memq feature vowls--single-server-features)
        (seq-take servers 1)
      servers)))

(defun vowls--sort-servers (servers)
  "Return SERVERS sorted by priority, highest first, keeping their order otherwise."
  (cl-stable-sort (copy-sequence servers) #'> :key #'vowls-server-priority))

(provide 'vowls-route)

;;; vowls-route.el ends here
