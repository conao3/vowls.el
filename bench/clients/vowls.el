;;; vowls.el --- vowls with its default settings  -*- lexical-binding: t; -*-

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

;; vowls with its default settings, using rust-analyzer from
;; `eglot-server-programs' as a user coming from Eglot would.  When the
;; bench directory is inside a checkout of vowls.el, the package is
;; loaded from that checkout (byte-compile it first with `make build');
;; otherwise from the Emacs of the flake.

;;; Code:

(let ((checkout (expand-file-name ".." vowls-bench-dir)))
  (when (file-exists-p (expand-file-name "vowls.el" checkout))
    (add-to-list 'load-path checkout)))
(require 'eglot)
(require 'vowls)
(require 'lisp-mnt)

(setq vowls-bench-client-connect
      (lambda ()
        (unless vowls-mode
          (vowls-ensure))))

(global-set-key (kbd "<f5>") #'vowls-format-buffer)

(setq vowls-bench-client-features
      (list :version (lm-version (locate-library "vowls.el"))
            :compiled (if (compiled-function-p (symbol-function 'vowls-completion-at-point)) t :false)
            :events-buffer vowls-events-buffer-size
            :semantic-tokens (if vowls-semantic-tokens t :false)
            :inlay-hints (if vowls-inlay-hints t :false)
            :on-type-formatting (if vowls-on-type-formatting t :false)))

;;; vowls.el ends here
