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
  "Call `make-process' with ARGS, on the host of `default-directory'.
Send input to the process with `vowls--process-send', because the tty
of a remote one may not be ready yet."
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
          (when tty (vowls--await-tty process))
          process)))))

(defconst vowls--tty-timeout 30
  "Seconds a remote process has to set its tty up before it is deleted.")

(defun vowls--await-tty (process)
  "Hold the input and output of PROCESS until its tty is set up.
PROCESS prints control-f once the tty is raw; input sent earlier may
get lost.  Nothing waits for it: `vowls--when-process-ready' queues the
input, and a filter drops the output up to control-f and then puts the
filter of PROCESS back.  Call this again after replacing the filter or
the sentinel."
  (unless (process-get process 'vowls-tty-pending)
    (process-put process 'vowls-tty-pending t)
    (process-put process 'vowls-tty-output "")
    (process-put process 'vowls-tty-timer
                 (run-at-time vowls--tty-timeout nil
                              (lambda ()
                                (when (process-live-p process)
                                  (delete-process process))))))
  (add-function :before (process-sentinel process) #'vowls--tty-sentinel)
  (unless (eq (process-filter process) #'vowls--tty-filter)
    (process-put process 'vowls-tty-filter (process-filter process))
    (set-process-filter process #'vowls--tty-filter)))

(defun vowls--tty-cancel-timer (process)
  "Cancel the timer that limits the tty setup of PROCESS."
  (when-let* ((timer (process-get process 'vowls-tty-timer)))
    (cancel-timer timer)
    (process-put process 'vowls-tty-timer nil)))

(defun vowls--tty-sentinel (process _event)
  "Stop waiting for the tty of PROCESS once PROCESS has exited."
  (unless (process-live-p process)
    (vowls--tty-cancel-timer process)))

(defun vowls--tty-filter (process string)
  "Look for the end of the tty setup of PROCESS in its output STRING."
  (let* ((output (concat (process-get process 'vowls-tty-output) string))
         (pos (string-search "\6" output)))
    (process-put process 'vowls-tty-output output)
    (when pos
      (let ((filter (process-get process 'vowls-tty-filter))
            (rest (substring output (1+ pos))))
        (vowls--tty-cancel-timer process)
        (process-put process 'vowls-tty-output nil)
        (set-process-filter process filter)
        (unless (string-empty-p rest)
          ;; The default filter inserts into the buffer of PROCESS, if any.
          (funcall (if (functionp filter) filter #'internal-default-process-filter)
                   process rest))
        ;; Input sent while the queue runs joins its end, so the order stays.
        (while-let ((queue (process-get process 'vowls-tty-queue)))
          (process-put process 'vowls-tty-queue (cdr queue))
          (condition-case err
              (funcall (car queue))
            (error (message "[vowls] Sending to %s failed: %s"
                            (process-name process) (error-message-string err)))))
        (process-put process 'vowls-tty-pending nil)))))

(defun vowls--when-process-ready (process function)
  "Call FUNCTION, which sends input to PROCESS, once PROCESS can take it."
  (if (process-get process 'vowls-tty-pending)
      (process-put process 'vowls-tty-queue
                   (append (process-get process 'vowls-tty-queue) (list function)))
    (funcall function)))

(defun vowls--process-send (process string)
  "Send STRING to PROCESS once its tty is set up."
  (vowls--when-process-ready process (lambda () (process-send-string process string))))

(defun vowls--remote-run (directory script input &optional eof)
  "Run the shell SCRIPT in the remote DIRECTORY and return a vow for its output.
INPUT is sent to it, followed by an empty line.  When EOF is non-nil,
the standard input of SCRIPT ends after INPUT instead."
  (let* ((default-directory directory)
         (input (encode-coding-string input 'utf-8-unix))
         (size (length input)))
    (vow-catch
     (vow-process-run
      ;; A raw tty passes control-d as a byte, so the shell ends the input.
      (cond ((not eof) (list "/bin/sh" "-c" script))
            ((zerop size) (list "/bin/sh" "-c" "exec /bin/sh -c \"$1\" </dev/null" "sh" script))
            (t (list "/bin/sh" "-c" "head -c \"$1\" | /bin/sh -c \"$2\""
                     "sh" (number-to-string size) script)))
      :make-process
      (lambda (&rest args)
        (let ((process (apply #'vowls--make-process args)))
          (unless (and eof (zerop size))
            (condition-case err
                (vowls--process-send process (if eof input (concat input "\n")))
              (error (when (process-live-p process) (signal (car err) (cdr err))))))
          process))
      :coding 'no-conversion :decode 'utf-8-unix :stderr nil)
     (lambda (reason)
       (vow-rejected
        (if (eq (car-safe reason) 'vow-process-failed)
            (list 'vowls-remote-failed (nth 4 reason))
          reason))))))

(defconst vowls--read-lines-script
  "while IFS= read -r f; do \
if [ -z \"$f\" ]; then IFS= read -r e; printf '\\002%s\\n' \"$e\"; continue; fi; \
IFS= read -r s; printf '\\001\\n'; sed -n \"$s\" \"$f\" 2>/dev/null; echo; done"
  "Script printing lines of files over a persistent pipe.
It reads pairs of file name and sed program and prints control-a before
each file's output.  An empty line ends a batch; the line after it is
printed after control-b, so that no line of a file looks like the end.")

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
                   (while (setq pos (and (plist-get entry :queue)
                                         (string-match
                                          (format "\2%s\r?\n" (nth 3 (car (plist-get entry :queue))))
                                          buf)))
                     (let ((end (match-end 0))
                           (raw (substring buf 0 pos))
                           (req (pop (plist-get entry :queue))))
                       (setq buf (substring buf end))
                       (condition-case err
                           (funcall (nth 1 req)
                                    (vowls--parse-remote-lines
                                     (decode-coding-string raw 'utf-8-unix)
                                     (nth 0 req)))
                         (error (funcall (nth 2 req) err)))))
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
         (end (format "%015x" (random (ash 1 60))))
         (payload
          (concat
           (mapconcat (pcase-lambda (`(,file . ,lines))
                        (format "%s\n%s" (file-local-name file)
                                (mapconcat (lambda (n) (format "%d{=;p;}" (1+ n)))
                                           (sort (delete-dups (copy-sequence lines)) #'<) ";")))
                      files "\n")
           "\n\n" end "\n")))
    (pcase-let ((`(,vow ,resolve ,reject) (vow-with-resolvers)))
      (plist-put entry :queue
                 (nconc (plist-get entry :queue)
                        (list (list files resolve reject end))))
      (vowls--process-send proc (encode-coding-string payload 'utf-8-unix))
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
set --; while IFS= read -r d && [ -n \"$d\" ]; do [ -d \"$d\" ] && set -- \"$@\" \"$d\"; done
if [ $# -eq 0 ]; then cat >/dev/null; exit 0; fi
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
It skips missing directories, because inotifywait would exit for one,
and ends when its input does.")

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
    (vowls--process-send
     process (concat (mapconcat (lambda (d) (directory-file-name (file-local-name d)))
                                ;; The script reads one name per line.
                                (cl-remove-if (lambda (d) (string-search "\n" d)) directories)
                                "\n")
                     "\n\n"))
    process))

(provide 'vowls-remote)

;;; vowls-remote.el ends here
