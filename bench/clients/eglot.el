;;; eglot.el --- Eglot with its default settings  -*- lexical-binding: t; -*-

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

;; Eglot as shipped with Emacs, with the default settings.

;;; Code:

(require 'eglot)
(require 'lisp-mnt)

(setq vowls-bench-client-connect
      (lambda ()
        (unless (eglot-managed-p)
          (eglot-ensure)
          ;; eglot-ensure connects after the next command; run that hook now.
          (run-hooks 'post-command-hook))))

(global-set-key (kbd "<f5>") #'eglot-format-buffer)

(setq vowls-bench-client-features
      (list :version (lm-version (locate-library "eglot.el"))
            :events-buffer (format "%S" eglot-events-buffer-config)
            :semantic-tokens (if (fboundp 'eglot-semantic-tokens-mode) t :false)
            :inlay-hints t))

;;; eglot.el ends here
