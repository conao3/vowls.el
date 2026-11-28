;;; none.el --- No LSP client, the floor of the measurements  -*- lexical-binding: t; -*-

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

;; rust-mode and corfu without a language server.  The latencies of this
;; client are what the editor costs on this machine, the floor that no
;; LSP client can go below.  Its operations have no results.

;;; Code:

(setq vowls-bench-client-connect #'ignore)

(defun vowls-bench-none-operation ()
  "Record that the operation in flight has no results, without a server."
  (interactive)
  (when vowls-bench--operation
    (vowls-bench-record 'operation :name (plist-get vowls-bench--operation :name)
                        :count :null :elapsed :null)
    (setq vowls-bench--operation nil)))

(global-set-key (kbd "<f5>") #'ignore)
(global-set-key (kbd "M-?") #'vowls-bench-none-operation)
(global-set-key (kbd "M-.") #'vowls-bench-none-operation)

(setq vowls-bench-client-features (list :lsp :false))

;;; none.el ends here
