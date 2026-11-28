;;; vowls-integration.el --- Tests with real language servers  -*- lexical-binding: t; -*-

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

;; Attach ruff and ty to one Python buffer and check that each server
;; does its part: both report diagnostics without replacing each
;; other's, ty completes, and ruff formats.  Run it in the development
;; shell, which has both servers: `make integration'.

;;; Code:

(require 'cort)
(require 'vowls)
(require 'python)

(defconst vowls-integration--source
  "import os


def add(a: int, b: int) -> int:
    return a + b


x: str = add(1, 2)
y=add
"
  "A Python file with a ruff diagnostic, a ty diagnostic and a line to format.")

(defvar vowls-integration--result nil
  "Plist of what the servers did, filled once by `vowls-integration--run'.")

(defun vowls-integration--wait-until (predicate seconds)
  "Wait until PREDICATE returns non-nil, at most SECONDS; return its value."
  (let ((deadline (+ (float-time) seconds)) value)
    (while (and (not (setq value (funcall predicate))) (< (float-time) deadline))
      (if vow--jobs-head (vow--drain) (accept-process-output nil 0.05)))
    value))

(defun vowls-integration--run ()
  "Open the file with ruff and ty and return what they did, as a plist."
  (or vowls-integration--result
      (let* ((dir (make-temp-file "vowls-integration" t))
             (file (expand-file-name "main.py" dir))
             ;; Flymake runs no backend on untrusted files.
             (trusted-content (list (file-name-as-directory dir)))
             (vowls-server-programs
              '((python-mode . (("ruff" "server" :vowls-features (:diagnostics :formatting))
                                ("ty" "server")))))
             (buffer nil))
        (with-temp-file file (insert vowls-integration--source))
        (unwind-protect
            (progn
              (setq buffer (find-file-noselect file))
              (with-current-buffer buffer
                (python-mode)
                (vowls-ensure)
                (let* ((servers vowls--servers)
                       (names (mapcar (lambda (s) (car (vowls--command (vowls-server-contact s))))
                                      servers)))
                  (vowls-integration--wait-until
                   (lambda () (cl-every #'vowls-server-ready-p servers)) 30)
                  ;; Batch Emacs runs no idle timers, so start Flymake here;
                  ;; it asks the servers that pull diagnostics.
                  (vowls-integration--wait-until
                   (lambda ()
                     (flymake-start)
                     (vowls-integration--wait-until #'ignore 1)
                     (cl-every (lambda (s) (alist-get s vowls--diagnostics)) servers))
                   30)
                  (let ((diagnostics
                         (mapcar (lambda (s)
                                   (cons (car (vowls--command (vowls-server-contact s)))
                                         (length (alist-get s vowls--diagnostics))))
                                 servers)))
                    ;; Complete `ad' after `y=' with ty.
                    (goto-char (point-max))
                    (insert "z = ad")
                    (let* ((capf (vowls-completion-at-point))
                           (candidates
                            (vowls-integration--wait-until
                             (lambda () (member "add" (all-completions "" (nth 2 capf))))
                             20)))
                      (delete-region (line-beginning-position) (point))
                      (vowls-format-buffer)
                      (vowls-integration--wait-until
                       (lambda () (save-excursion (goto-char (point-min)) (search-forward "y = add" nil t)))
                       20)
                      (setq vowls-integration--result
                            (list :servers names
                                  :diagnostics diagnostics
                                  :formatter (car (vowls--command
                                                   (vowls-server-contact (vowls-server-for :formatting))))
                                  :completion (and candidates t)
                                  :formatted (and (save-excursion (goto-char (point-min))
                                                                  (search-forward "y = add" nil t))
                                                  t))))))))
          (when (buffer-live-p buffer)
            (with-current-buffer buffer
              (let ((servers vowls--servers))
                (set-buffer-modified-p nil)
                (kill-buffer buffer)
                (dolist (s servers) (ignore-errors (delete-process (jsonrpc--process s)))))))
          (delete-directory dir t)))))

(cort-deftest vowls-integration/ruff-and-ty
  '((:equal (plist-get (vowls-integration--run) :servers) '("ruff" "ty"))
    ;; Each server keeps its own diagnostics.
    (:eq (cl-every (lambda (d) (> (cdr d) 0)) (plist-get (vowls-integration--run) :diagnostics)) t)
    (:equal (plist-get (vowls-integration--run) :formatter) "ruff")
    (:eq (plist-get (vowls-integration--run) :completion) t)
    (:eq (plist-get (vowls-integration--run) :formatted) t)))

;;; vowls-integration.el ends here
