;;; eglot-booster-io.el --- Eglot tuned with emacs-lsp-booster I/O  -*- lexical-binding: t; -*-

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

;; Eglot with the events buffer off and emacs-lsp-booster in its I/O only
;; mode, the setting eglot-booster recommends on Emacs 30 and later.

;;; Code:

(load (expand-file-name "eglot" (file-name-directory load-file-name)) nil t)
(require 'eglot-booster)

(setq eglot-events-buffer-config '(:size 0 :format full)
      eglot-booster-io-only t)
(eglot-booster-mode 1)

(setq vowls-bench-client-features
      (plist-put vowls-bench-client-features :events-buffer (format "%S" eglot-events-buffer-config)))
(setq vowls-bench-client-features
      (plist-put vowls-bench-client-features :booster "io-only"))

;;; eglot-booster-io.el ends here
