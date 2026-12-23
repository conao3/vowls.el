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

(defun vowls--uri-p (file)
  "Return non-nil if FILE is a URI rather than a file name.
A scheme has two or more characters, so Windows drives do not match."
  (and (stringp file)
       (string-match-p "\\`[[:alpha:]][[:alnum:]+.-]+:" file)))

(defun vowls--uri-openable-p (uri)
  "Return non-nil if a handler in `file-name-handler-alist' opens URI.
Without one, `expand-file-name' takes URI for a relative file name.
Handlers matching only a suffix, like that of \".gz\", do the same."
  (let ((default-directory "/"))
    (vowls--uri-p (expand-file-name uri))))

(defun vowls--file-remote (file)
  "Return the remote prefix of FILE, or nil for local files and URIs."
  (and (not (vowls--uri-p file)) (file-remote-p file)))

(defun vowls--file-buffer (file)
  "Return the buffer visiting FILE, or nil, without asking a remote host.
FILE may also be a URI that a file name handler opens."
  (when file
    (if (or (vowls--uri-p file) (file-remote-p file))
        (cl-find-if (lambda (b)
                      (or (equal (buffer-local-value 'buffer-file-name b) file)
                          (equal (buffer-local-value 'buffer-file-truename b) file)))
                    (buffer-list))
      (find-buffer-visiting file))))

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
  (unless (plist-member args :noquery)
    (setq args (plist-put args :noquery t)))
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
  (let ((filter (process-filter process))
        (output "")
        (deadline (+ (float-time) 10)))
    (unwind-protect
        (progn
          (set-process-filter process
                              (lambda (_ string)
                                (setq output (concat output string))))
          (while (and (process-live-p process)
                      (not (string-search "\6" output))
                      (< (float-time) deadline))
            (accept-process-output process 0.1)))
      (set-process-filter process filter))
    (when-let* ((pos (string-search "\6" output)))
      (let ((rest (substring output (1+ pos))))
        (unless (string-empty-p rest)
          (cond
           ((functionp filter)
            (funcall filter process rest))
           ((buffer-live-p (process-buffer process))
            (with-current-buffer (process-buffer process)
              (save-excursion
                (goto-char (process-mark process))
                (insert rest)
                (set-marker (process-mark process) (point)))))))))))

(defun vowls--remote-run (directory script input)
  "Run the shell SCRIPT in the remote DIRECTORY and return a vow for its output.
INPUT is sent to it, followed by an empty line."
  (let ((default-directory directory))
    (vow-catch
     (vow-process-run (list "/bin/sh" "-c" script)
                      :make-process #'vowls--make-process
                      :coding 'no-conversion :decode 'utf-8-unix :stderr nil
                      :input (concat (encode-coding-string input 'utf-8-unix) "\n")
                      :eof nil)
     (lambda (reason)
       (vow-rejected
        (if (eq (car-safe reason) 'vow-process-failed)
            (list 'vowls-remote-failed (nth 4 reason))
          reason))))))

(defconst vowls--read-lines-script
  "while IFS= read -r f; do if [ -z \"$f\" ]; then printf '\\002\\n'; continue; fi; \
IFS= read -r s; printf '\\001\\n'; sed -n \"$s\" \"$f\" 2>/dev/null; echo; done"
  "Script printing lines of files over a persistent pipe.
It reads pairs of file name and sed program, prints control-a before each
file's output, and prints control-b when an empty line ends a batch.")

(defvar vowls--remote-readers (make-hash-table :test #'equal)
  "Map remote prefixes to persistent line-reader state plists.")

(defun vowls--parse-remote-lines (output files)
  "Parse `vowls--read-lines-script' OUTPUT for FILES."
  (let ((lines (split-string output "\n"))
        (remaining (copy-sequence files))
        result)
    (while lines
      (let ((line (pop lines)))
        (cond ((equal line "\1") (push (list (car (pop remaining))) result))
              ((string-match-p "\\`[0-9]+\\'" line)
               (push (cons (1- (string-to-number line))
                           (string-remove-suffix "\r" (or (pop lines) "")))
                     (cdar result))))))
    (mapcar (lambda (cell) (cons (car cell) (nreverse (cdr cell)))) (nreverse result))))

(defun vowls--ensure-remote-reader (remote)
  "Return the persistent line-reader state for REMOTE, starting it if needed."
  (let ((state (gethash remote vowls--remote-readers)))
    (if (and state (process-live-p (plist-get state :process)))
        state
      (let* ((default-directory (concat remote "/"))
             (entry (list :process nil :output "" :queue nil))
             (proc
              (vowls--make-process
               :name (format "vowls-reader %s" remote)
               :buffer nil
               :noquery t
               :connection-type 'pipe
               :coding 'no-conversion
               :command (list "/bin/sh" "-c" vowls--read-lines-script)
               :filter
               (lambda (_proc chunk)
                 (let ((buf (concat (plist-get entry :output)
                                    (if (multibyte-string-p chunk)
                                        (encode-coding-string chunk 'no-conversion)
                                      chunk)))
                       pos)
                   (while (setq pos (string-match "\2\r?\n" buf))
                     (let ((end (match-end 0))
                           (raw (substring buf 0 pos))
                           (req (pop (plist-get entry :queue))))
                       (setq buf (substring buf end))
                       (when req
                         (condition-case err
                             (funcall (nth 1 req)
                                      (vowls--parse-remote-lines
                                       (decode-coding-string raw 'utf-8-unix)
                                       (nth 0 req)))
                           (error (funcall (nth 2 req) err))))))
                   (plist-put entry :output buf)))
               :sentinel
               (lambda (p _event)
                 (unless (process-live-p p)
                   (when (eq (gethash remote vowls--remote-readers) entry)
                     (remhash remote vowls--remote-readers))
                   (let ((queue (plist-get entry :queue)))
                     (plist-put entry :queue nil)
                     (dolist (req queue)
                       (funcall (nth 2 req)
                                '(vowls-remote-failed "Remote reader exited")))))))))
        (plist-put entry :process proc)
        (puthash remote entry vowls--remote-readers)
        entry))))

(defun vowls--stop-remote-reader (remote)
  "Stop the persistent line-reader process for REMOTE."
  (when-let* ((entry (gethash remote vowls--remote-readers)))
    (remhash remote vowls--remote-readers)
    (let ((proc (plist-get entry :process)))
      (when (process-live-p proc)
        (ignore-errors (process-send-eof proc))
        (ignore-errors (delete-process proc))))))

(defun vowls--remote-lines (files)
  "Return a vow for the lines of FILES, files on one remote host.
FILES is a list of (FILE . LINES) with zero-based line numbers.  The
vow is fulfilled with a list of (FILE . ((LINE . TEXT) ...))."
  (let* ((remote (file-remote-p (caar files)))
         (entry (vowls--ensure-remote-reader remote))
         (proc (plist-get entry :process))
         (payload
          (concat
           (mapconcat (pcase-lambda (`(,file . ,lines))
                        (format "%s\n%s" (file-local-name file)
                                (mapconcat (lambda (n) (format "%d{=;p;}" (1+ n)))
                                           (sort (delete-dups (copy-sequence lines)) #'<) ";")))
                      files "\n")
           "\n\n")))
    (pcase-let ((`(,vow ,resolve ,reject) (vow-with-resolvers)))
      (plist-put entry :queue
                 (nconc (plist-get entry :queue)
                        (list (list files resolve reject))))
      (process-send-string proc (encode-coding-string payload 'utf-8-unix))
      vow)))

(defconst vowls--watch-script
  "pid=; t=; parent=$$
cleanup() {
  trap - EXIT INT TERM HUP PIPE
  [ -n \"$pid\" ] && kill \"$pid\" 2>/dev/null
  [ -n \"$t\" ] && rm -rf \"$t\"
}
on_sig() { cleanup; exit 0; }
trap cleanup EXIT
trap on_sig INT TERM HUP PIPE
set --; while IFS= read -r d && [ -n \"$d\" ]; do set -- \"$@\" \"$d\"; done
if command -v inotifywait >/dev/null 2>&1; then
inotifywait -mq -e create,modify,moved_from,moved_to,delete --format '%e %w/%f' \"$@\" </dev/null & pid=$!
else
t=$(mktemp -d) || exit 1
if stat -c %Y / >/dev/null 2>&1; then fmt='-c'; arg='%Y %s %n'; else fmt='-f'; arg='%m %z %N'; fi
snap() { find \"$@\" -maxdepth 1 -type f -exec stat \"$fmt\" \"$arg\" {} + 2>/dev/null; }
snap \"$@\" >\"$t/a\"
( spid=; sub_cleanup() { trap - EXIT INT TERM HUP PIPE; [ -n \"$spid\" ] && kill \"$spid\" 2>/dev/null; [ -n \"$t\" ] && rm -rf \"$t\"; exit 0; }; trap sub_cleanup EXIT INT TERM HUP PIPE; while [ -d \"$t\" ] && kill -0 \"$parent\" 2>/dev/null; do sleep 2 >/dev/null 2>&1 & spid=$!; wait \"$spid\" 2>/dev/null; spid=; [ -d \"$t\" ] && kill -0 \"$parent\" 2>/dev/null || break; snap \"$@\" >\"$t/b\"; awk '{ p = $0; sub(/^[^ ]* [^ ]* /, \"\", p) }
FILENAME == ARGV[1] { old[p] = $0; next }
{ if (!(p in old)) print \"CREATE \" p; else { if (old[p] != $0) print \"MODIFY \" p; delete old[p] } }
END { for (p in old) print \"DELETE \" p }' \"$t/a\" \"$t/b\"; mv \"$t/b\" \"$t/a\"; done ) </dev/null & pid=$!
fi
cat >/dev/null; cleanup"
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
