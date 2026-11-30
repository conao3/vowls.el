;;; vowls-remote.el --- Run programs on remote hosts without waiting  -*- lexical-binding: t; -*-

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

;; The file operations of TRAMP wait for the remote host.  The functions
;; here read files and watch directories with asynchronous processes
;; instead.  On methods that can, the processes have a connection of
;; their own without a tty, so the bytes of the language servers pass
;; unchanged.

;;; Code:

(require 'cl-lib)
(require 'vow)
(require 'files-x)

(defvar tramp-methods)
(declare-function tramp-direct-async-process-p "tramp" (&rest args))

(connection-local-set-profile-variables
 'vowls-direct-async '((tramp-direct-async-process . t)))
(connection-local-set-profiles '(:application vowls) 'vowls-direct-async)

(defun vowls--file-buffer (file)
  "Return the buffer visiting FILE, or nil, without asking a remote host."
  (if (file-remote-p file)
      (cl-find-if (lambda (b)
                    (or (equal (buffer-local-value 'buffer-file-name b) file)
                        (equal (buffer-local-value 'buffer-file-truename b) file)))
                  (buffer-list))
    (find-buffer-visiting file)))

(defun vowls--methods-without-tty ()
  "Return `tramp-methods' with direct processes that ask for no tty.
A tty would change the bytes and mix standard error into the output."
  (mapcar (lambda (method)
            (if (equal (cadr (assq 'tramp-direct-async (cdr method))) '("-t" "-t"))
                (cons (car method)
                      (cons '(tramp-direct-async t)
                            (assq-delete-all 'tramp-direct-async (copy-sequence (cdr method)))))
              method))
          tramp-methods))

(defun vowls--make-process (&rest args)
  "Call `make-process' with ARGS, on the host of `default-directory'."
  (if (not (file-remote-p default-directory))
      (apply #'make-process args)
    (require 'tramp)
    (let ((tramp-methods (vowls--methods-without-tty)))
      (with-connection-local-application-variables 'vowls
        (let* ((tty (not (tramp-direct-async-process-p)))
               (process
                (apply #'make-process
                       :file-handler t
                       :command (append (list "/bin/sh" "-c"
                                              (if tty
                                                  "stty raw -echo; printf '\\006'; \"$@\"; exit $?"
                                                "\"$@\"; exit $?")
                                              "sh")
                                        (plist-get args :command))
                       (cl-loop for (key value) on args by #'cddr
                                unless (memq key '(:command :file-handler))
                                nconc (list key value)))))
          (when tty (vowls--wait-for-tty process))
          process)))))

(defun vowls--wait-for-tty (process)
  "Wait until PROCESS has set its tty up; input sent earlier may get lost."
  (let ((filter (process-filter process)) (output "") (deadline (+ (float-time) 10)))
    (set-process-filter process (lambda (_ string) (setq output (concat output string))))
    (while (and (process-live-p process) (not (string-search "\6" output))
                (< (float-time) deadline))
      (accept-process-output process 0.1))
    (set-process-filter process filter)
    (let ((rest (cadr (split-string output "\6"))))
      (unless (member rest '(nil "")) (funcall filter process rest)))))

(defun vowls--remote-run (directory script input)
  "Run the shell SCRIPT in the remote DIRECTORY and return a vow for its output.
INPUT is sent to it, followed by an empty line."
  (let ((default-directory directory)
        (buffer (generate-new-buffer " *vowls-remote*")))
    (vow-new
     (lambda (resolve reject)
       (condition-case err
           (let ((process
                  (vowls--make-process
                   :name "vowls-remote" :buffer buffer :noquery t
                   :connection-type 'pipe :coding 'no-conversion
                   :command (list "/bin/sh" "-c" script)
                   :sentinel
                   (lambda (process _event)
                     (unless (process-live-p process)
                       (when (buffer-live-p buffer)
                         (let ((output (with-current-buffer buffer (buffer-string))))
                           (kill-buffer buffer)
                           (if (zerop (process-exit-status process))
                               (funcall resolve (decode-coding-string output 'utf-8-unix))
                             (funcall reject (list 'vowls-remote-failed output))))))))))
             (process-send-string process (concat (encode-coding-string input 'utf-8-unix) "\n")))
         (error
          (when (buffer-live-p buffer) (kill-buffer buffer))
          (funcall reject err)))))))

(defconst vowls--read-lines-script
  "while IFS= read -r f && [ -n \"$f\" ]; do IFS= read -r s; printf '\\001\\n'; \
sed -n \"$s\" \"$f\" 2>/dev/null; echo; done"
  "Script printing lines of files.
It reads a file name and a sed program for each file and prints a line
with a control-a before the output of each of them.")

(defun vowls--remote-lines (files)
  "Return a vow for the lines of FILES, files on one remote host.
FILES is a list of (FILE . LINES) with zero-based line numbers.  The
vow is fulfilled with a list of (FILE . ((LINE . TEXT) ...))."
  (vow-then
   (vowls--remote-run
    (concat (file-remote-p (caar files)) "/")
    vowls--read-lines-script
    (mapconcat (pcase-lambda (`(,file . ,lines))
                 (format "%s\n%s\n" (file-local-name file)
                         (mapconcat (lambda (n) (format "%d{=;p;}" (1+ n)))
                                    (sort (delete-dups (copy-sequence lines)) #'<) ";")))
               files))
   (lambda (output)
     (let ((lines (split-string output "\n")) result)
       (while lines
         (let ((line (pop lines)))
           (cond ((equal line "\1") (push (list (car (pop files))) result))
                 ((string-match-p "\\`[0-9]+\\'" line)
                  (push (cons (1- (string-to-number line)) (string-remove-suffix "\r" (pop lines)))
                        (cdar result))))))
       (mapcar (lambda (cell) (cons (car cell) (nreverse (cdr cell)))) result)))))

(defconst vowls--watch-script
  "set --; while IFS= read -r d && [ -n \"$d\" ]; do set -- \"$@\" \"$d\"; done
if command -v inotifywait >/dev/null 2>&1; then
inotifywait -mq -e create,modify,moved_from,moved_to,delete --format '%e %w/%f' \"$@\" </dev/null & pid=$!
else
t=$(mktemp -d) || exit 1
if stat -c %Y / >/dev/null 2>&1; then fmt='-c'; arg='%Y %s %n'; else fmt='-f'; arg='%m %z %N'; fi
snap() { find \"$@\" -maxdepth 1 -type f -exec stat \"$fmt\" \"$arg\" {} + 2>/dev/null; }
snap \"$@\" >\"$t/a\"
( while sleep 2; do snap \"$@\" >\"$t/b\"; awk '{ p = $0; sub(/^[^ ]* [^ ]* /, \"\", p) }
FILENAME == ARGV[1] { old[p] = $0; next }
{ if (!(p in old)) print \"CREATE \" p; else { if (old[p] != $0) print \"MODIFY \" p; delete old[p] } }
END { for (p in old) print \"DELETE \" p }' \"$t/a\" \"$t/b\"; mv \"$t/b\" \"$t/a\"; done ) </dev/null & pid=$!
fi
cat >/dev/null; kill $pid 2>/dev/null; [ -n \"$t\" ] && rm -rf \"$t\""
  "Script printing the changes of the files in the directories it reads.
It ends when its input does.")

(defun vowls--remote-watch (directories function)
  "Watch DIRECTORIES of one remote host and return the process that does.
FUNCTION is called with `created', `changed' or `deleted' and the file
name of each change."
  (let* ((remote (file-remote-p (car directories)))
         (default-directory (concat remote "/"))
         (rest "")
         (process
          (vowls--make-process
           :name "vowls-watch" :buffer nil :noquery t
           :connection-type 'pipe :coding 'utf-8-unix
           :command (list "/bin/sh" "-c" vowls--watch-script)
           :filter
           (lambda (_process output)
             (let ((lines (split-string (concat rest output) "\n")))
               (setq rest (car (last lines)))
               (dolist (line (butlast lines))
                 (when (string-match "\\`\\([A-Z_]+\\)\\S-* \\(/.*\\)" line)
                   (let ((action (pcase (match-string 1 line)
                                   ((or "CREATE" "MOVED_TO") 'created)
                                   ("MODIFY" 'changed)
                                   ((or "DELETE" "MOVED_FROM") 'deleted))))
                     (when action
                       (funcall function action
                                (concat remote (replace-regexp-in-string
                                                "//+" "/" (match-string 2 line)))))))))))))
    (process-send-string
     process (concat (mapconcat (lambda (d) (directory-file-name (file-local-name d)))
                                directories "\n")
                     "\n\n"))
    process))

(provide 'vowls-remote)

;;; vowls-remote.el ends here
