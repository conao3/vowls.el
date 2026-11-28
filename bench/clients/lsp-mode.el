;;; lsp-mode.el --- lsp-mode built with plists  -*- lexical-binding: t; -*-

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

;; lsp-mode byte-compiled with LSP_USE_PLISTS=true, as its performance
;; guide recommends.  The settings below only keep it from asking
;; questions in the minibuffer.

;;; Code:

;; The plist build needs this at load time too.
(setenv "LSP_USE_PLISTS" "true")
(setq lsp-session-file (make-temp-file "vowls-bench-lsp-session")
      lsp-auto-guess-root t
      lsp-file-watch-threshold 100000
      lsp-restart 'ignore
      lsp-enable-suggest-server-download nil
      lsp-keep-workspace-alive nil)
(load "lsp-mode-autoloads" nil t)
(require 'lsp-mode)
(require 'lisp-mnt)

(setq vowls-bench-client-connect
      (lambda ()
        (unless (bound-and-true-p lsp-mode)
          (lsp))))

(global-set-key (kbd "<f5>") #'lsp-format-buffer)

(setq vowls-bench-client-features
      (list :version (let ((file (locate-library "lsp-mode.el")))
                      (or (lm-version file)
                          (and (string-match "lsp-mode-\\([0-9.]+\\)" file) (match-string 1 file))
                          :null))
            :use-plists (if lsp-use-plists t :false)
            :semantic-tokens (if lsp-semantic-tokens-enable t :false)
            :inlay-hints (if lsp-inlay-hint-enable t :false)
            :lens (if lsp-lens-enable t :false)
            :breadcrumb (if lsp-headerline-breadcrumb-enable t :false)))

;;; lsp-mode.el ends here
