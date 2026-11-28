;;; lsp-mode-booster.el --- lsp-mode with emacs-lsp-booster  -*- lexical-binding: t; -*-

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

;; lsp-mode built with plists and wrapped with emacs-lsp-booster as the
;; booster README describes.

;;; Code:

(load (expand-file-name "lsp-mode" (file-name-directory load-file-name)) nil t)

(defun vowls-bench-lsp-booster--json-parse (old-fn &rest args)
  "Read bytecode from emacs-lsp-booster, or call OLD-FN with ARGS."
  (or (when (equal (following-char) ?#)
        (let ((bytecode (read (current-buffer))))
          (when (byte-code-function-p bytecode)
            (funcall bytecode))))
      (apply old-fn args)))
(advice-add 'json-parse-buffer :around #'vowls-bench-lsp-booster--json-parse)

(defun vowls-bench-lsp-booster--final-command (old-fn cmd &optional test?)
  "Prefix the server command from OLD-FN with emacs-lsp-booster.
CMD and TEST? are passed to OLD-FN."
  (let ((orig-result (funcall old-fn cmd test?)))
    (if (and (not test?) (not (file-remote-p default-directory)) lsp-use-plists
             (not (functionp 'json-rpc-connection)) (executable-find "emacs-lsp-booster"))
        (progn
          (when-let* ((command-from-exec-path (executable-find (car orig-result))))
            (setcar orig-result command-from-exec-path))
          (cons "emacs-lsp-booster" orig-result))
      orig-result)))
(advice-add 'lsp-resolve-final-command :around #'vowls-bench-lsp-booster--final-command)

(setq vowls-bench-client-features
      (plist-put vowls-bench-client-features :booster "bytecode"))

;;; lsp-mode-booster.el ends here
