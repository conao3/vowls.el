;;; bench.el --- Replay editing sessions and record responsiveness  -*- lexical-binding: t; -*-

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

;; Loaded by a graphical Emacs started with `emacs -Q -l bench.el'.
;; The runner (bench/vowls-bench) passes the configuration in the
;; environment:
;;
;;   VOWLS_BENCH_CLIENT        client file name in bench/clients/ without .el
;;   VOWLS_BENCH_TARGET        checkout of the target project
;;   VOWLS_BENCH_SCENES        scene file to load
;;   VOWLS_BENCH_OUT           JSON Lines file to append records to
;;   VOWLS_BENCH_ROUND         round number recorded in every record
;;
;; Keys are put into `unread-command-events' one at a time by timers at
;; scheduled times, so they run through the real command loop.  The
;; latency of a key is the time from its scheduled time until its
;; command has finished and the frame has been redisplayed.  When Emacs
;; is busy the timer that inserts the key fires late, and that delay is
;; part of the latency.  Main-thread stalls are measured as the delay of
;; a 10 ms repeating timer.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'xref)

(defvar vowls-bench-dir (file-name-directory (or load-file-name buffer-file-name)))
(defvar vowls-bench-client (getenv "VOWLS_BENCH_CLIENT"))
(defvar vowls-bench-corfu "default" "Corfu profile in use: `default' or `aggressive'.")
(defvar vowls-bench-target (file-name-as-directory (getenv "VOWLS_BENCH_TARGET")))
(defvar vowls-bench-out (getenv "VOWLS_BENCH_OUT"))
(defvar vowls-bench-round (string-to-number (or (getenv "VOWLS_BENCH_ROUND") "1")))
(defvar vowls-bench-scene nil "Name of the scene being replayed.")

(defun vowls-bench-record (type &rest plist)
  "Append a record of TYPE with PLIST to the output file."
  (let ((record (append (list :type (symbol-name type) :client vowls-bench-client
                              :corfu vowls-bench-corfu :round vowls-bench-round
                              :input vowls-bench-input
                              :scene (or vowls-bench-scene :null) :time (float-time))
                        plist)))
    (write-region (concat (json-serialize record :null-object :null :false-object :false) "\n")
                  nil vowls-bench-out 'append 'silent)))

;;; Common editor settings

(setq create-lockfiles nil
      auto-save-default nil
      make-backup-files nil
      trusted-content :all
      xref-prompt-for-identifier nil
      confirm-kill-processes nil
      inhibit-startup-screen t
      frame-title-format "vowls-bench")

(require 'rust-mode)
(add-to-list 'auto-mode-alist '("\\.rs\\'" . rust-mode))

(require 'corfu)
(require 'corfu-auto)
(setq corfu-auto t)
(defvar vowls-bench--corfu-defaults (cons corfu-auto-delay corfu-auto-prefix))
(global-corfu-mode 1)

(defun vowls-bench-use-corfu (profile)
  "Switch corfu to PROFILE, `default' or `aggressive'."
  (setq vowls-bench-corfu profile)
  (pcase profile
    ("default" (setq corfu-auto-delay (car vowls-bench--corfu-defaults)
                     corfu-auto-prefix (cdr vowls-bench--corfu-defaults)))
    ("aggressive" (setq corfu-auto-delay 0 corfu-auto-prefix 1))
    (_ (error "Unknown corfu profile: %s" profile))))

;;; Client

(defvar vowls-bench-client-connect nil
  "Function that connects the current buffer to the client's server.")
(defvar vowls-bench-client-features nil
  "Plist of the client's features that are enabled, recorded once.")

(load (expand-file-name (format "clients/%s" vowls-bench-client) vowls-bench-dir) nil t)

;;; Main-thread stalls

(defvar vowls-bench--tick-last nil)
(defvar vowls-bench--stalls nil "Delays of the 10 ms timer in seconds.")
(defvar vowls-bench--scene-start nil "Time the scene being replayed started.")
(defvar vowls-bench--gc-start (cons 0 0.0) "(GCS-DONE . GC-ELAPSED) when the scene started.")
(run-with-timer 0 0.01 (lambda ()
                         (let ((now (float-time)))
                           (when vowls-bench--tick-last
                             (let ((delay (- now vowls-bench--tick-last 0.01)))
                               (push delay vowls-bench--stalls)
                               ;; Record each long stall with what ran last, to find its cause.
                               (when (and vowls-bench-scene (> delay 0.05))
                                 (vowls-bench-record
                                  'stall :ms (* 1000 delay)
                                  :at (* 1000 (- vowls-bench--tick-last vowls-bench--scene-start))
                                  :command (format "%s" last-command)
                                  :pending-keys (length vowls-bench--pending)))))
                           (setq vowls-bench--tick-last now))))

;;; Keys

(defvar vowls-bench--pending nil "Queue of (SCHEDULED SEQ EVENT) for injected keys, oldest first.")
(defvar vowls-bench--seq 0)
(defvar vowls-bench--last-finish 0.0 "Time the last injected key finished.")
(defvar vowls-bench--last-key-time nil)

(defun vowls-bench--finish-key (command error)
  "Record the oldest pending key as finished by COMMAND.
ERROR is non-nil when the command signaled."
  (when vowls-bench--pending
    (redisplay)
    (setq vowls-bench--last-finish (float-time))
    (pcase-let ((`(,scheduled ,seq ,event) (pop vowls-bench--pending)))
      (vowls-bench-record
       'key :seq seq :key (format "%S" event) :command (format "%s" command)
       :error (if error t :false)
       :match (if (equal (vowls-bench--normalize event) last-command-event) t :false)
       :latency (* 1000 (- (float-time) scheduled))))))

(add-hook 'post-command-hook (lambda () (vowls-bench--finish-key this-command nil)) 90)

(setq command-error-function
      (let ((orig command-error-function))
        (lambda (data context caller)
          (vowls-bench--finish-key this-command t)
          (when (and vowls-bench--operation
                     (memq this-command '(xref-find-references xref-find-definitions)))
            (vowls-bench-record 'operation :name (plist-get vowls-bench--operation :name)
                                :count :null :elapsed :null :error (error-message-string data))
            (setq vowls-bench--operation nil))
          (funcall orig data context caller))))

(defun vowls-bench--normalize (event)
  "Return EVENT as `last-command-event' holds it.
`function-key-map' turns the `return' key into RET."
  (if (eq event 'return) ?\r event))

(defvar vowls-bench-input (or (getenv "VOWLS_BENCH_INPUT") "unread")
  "How keys are injected: `unread' puts them into `unread-command-events',
`xdotool' types them as X key events through xdotool.")

(defun vowls-bench--xdotool-args (event)
  "Return the xdotool arguments that type EVENT."
  (pcase event
    ('return '("key" "Return"))
    ('f5 '("key" "F5"))
    ((pred (lambda (e) (and (integerp e) (/= 0 (logand e ?\M-\0)))))
     (list "key" (concat "alt+" (vowls-bench--keysym (logand event (lognot ?\M-\0))))))
    ((pred (lambda (e) (and (integerp e) (< e 32))))
     (list "key" (concat "ctrl+" (string (+ event 96)))))
    (_ (list "type" (string event)))))

(defun vowls-bench--keysym (char)
  "Return the X keysym name of the printable CHAR."
  (pcase char
    (?. "period") (?, "comma") (?? "question") (?< "less") (?> "greater")
    (_ (string char))))

(defun vowls-bench-key (event)
  "Return a step that injects EVENT at its scheduled time."
  (lambda (scheduled)
    (setq vowls-bench--last-key-time scheduled)
    (setq vowls-bench--pending
          (append vowls-bench--pending (list (list scheduled (cl-incf vowls-bench--seq) event))))
    (if (equal vowls-bench-input "xdotool")
        (apply #'call-process "xdotool" nil 0 nil (vowls-bench--xdotool-args event))
      (setq unread-command-events (append unread-command-events (list event))))))

(defun vowls-bench-type (string &optional gap)
  "Return steps that type STRING with GAP seconds between keys."
  (mapcar (lambda (c) (cons (or gap 0.12) (vowls-bench-key (if (eq c ?\n) 'return c)))) string))

(defun vowls-bench-call (function)
  "Return a step that calls FUNCTION without recording it as a key."
  (lambda (_scheduled) (funcall function)))

;;; Completion popups

(defvar vowls-bench--popups nil)
(advice-add 'corfu--setup :after
            (lambda (beg &rest _)
              (when vowls-bench--last-key-time
                (push (- (float-time) vowls-bench--last-key-time) vowls-bench--popups)
                ;; Where the popup opened: the last key and the input so far.
                (vowls-bench-record
                 'popup :seq vowls-bench--seq
                 :ms (* 1000 (- (float-time) vowls-bench--last-key-time))
                 :text (buffer-substring-no-properties (max (point-min) beg) (point))
                 :line (buffer-substring-no-properties (line-beginning-position) (point))))))

;;; Operations: when results appear and how many

(defvar vowls-bench--operation nil
  "Plist of the operation in flight: :name :start.")

(defun vowls-bench-start-operation (name)
  "Return a step that marks the start of the operation NAME."
  (lambda (scheduled)
    (setq vowls-bench--operation (list :name name :start scheduled))))

(defun vowls-bench-operation-result (count)
  "Record that the operation in flight produced COUNT results."
  (when vowls-bench--operation
    (vowls-bench-record
     'operation :name (plist-get vowls-bench--operation :name) :count count
     :elapsed (* 1000 (- (float-time) (plist-get vowls-bench--operation :start))))
    (setq vowls-bench--operation nil)))

(defun vowls-bench--show-references (fetcher alist)
  "Show references from FETCHER with ALIST without selecting their window."
  (let ((xrefs (funcall fetcher)))
    (vowls-bench-operation-result (length xrefs))
    (save-selected-window
      (xref--show-xref-buffer (lambda () xrefs) alist))))

(defun vowls-bench--show-definitions (fetcher alist)
  "Show definitions from FETCHER with ALIST the default way and record them."
  (let ((xrefs (funcall fetcher)))
    (vowls-bench-operation-result (length xrefs))
    (xref-show-definitions-buffer (lambda () xrefs) alist)))

(setq xref-show-xrefs-function #'vowls-bench--show-references
      xref-show-definitions-function #'vowls-bench--show-definitions)

(defun vowls-bench-close-xref ()
  "Close the windows that show xref results."
  (dolist (w (window-list))
    (when (string-prefix-p "*xref" (buffer-name (window-buffer w)))
      (delete-window w))))

;;; Profiles

(defvar vowls-bench-profile-dir (let ((dir (getenv "VOWLS_BENCH_PROFILE")))
                                  (and dir (not (string-empty-p dir)) dir))
  "Directory to write a CPU profile of each scene to, or nil.")

(defun vowls-bench--profile-start ()
  "Start the CPU profiler for a scene when profiles are asked for."
  (when vowls-bench-profile-dir
    (require 'profiler)
    (when (profiler-running-p) (profiler-stop))
    (profiler-reset)
    (profiler-start (if (equal (getenv "VOWLS_BENCH_PROFILE_MODE") "mem") 'mem 'cpu))))

(defun vowls-bench--profile-entry (entry)
  "Return a short text for the profiler ENTRY."
  (if (symbolp entry)
      (symbol-name entry)
    (truncate-string-to-width
     (let ((print-length 4) (print-level 3)) (prin1-to-string entry))
     120)))

(defun vowls-bench--profile-tree (tree depth-limit)
  "Insert TREE, a profiler call tree, down to DEPTH-LIMIT."
  (profiler-calltree-sort tree #'profiler-calltree-count>)
  (cl-labels ((walk (node depth)
                (when (and (< depth depth-limit)
                           (>= (profiler-calltree-count node) (if profiler-cpu-log 5 1000000)))
                  (insert (format "%s%6d %s\n" (make-string depth ?\s)
                                  (profiler-calltree-count node)
                                  (vowls-bench--profile-entry (profiler-calltree-entry node))))
                  (dolist (c (profiler-calltree-children node)) (walk c (1+ depth))))))
    (dolist (c (profiler-calltree-children tree)) (walk c 0))))

(defun vowls-bench--profile-write ()
  "Write the scene's CPU profile as text: the callers of the hot functions, then the calls."
  (when (and vowls-bench-profile-dir (profiler-running-p))
    (profiler-stop)
    (let ((log (or profiler-cpu-log profiler-memory-log))
          (file (expand-file-name (format "%s-%s-%d-%s.txt" vowls-bench-client vowls-bench-corfu
                                          vowls-bench-round vowls-bench-scene)
                                  vowls-bench-profile-dir)))
      (when log
        (make-directory vowls-bench-profile-dir t)
        (with-temp-file file
          (insert (if profiler-cpu-log
                      "* Hot functions and their callers (samples of about 1 ms)\n"
                    "* Functions that allocate and their callers (bytes)\n"))
          (vowls-bench--profile-tree (profiler-calltree-build log :reverse t) 8)
          (insert "\n* Call tree\n")
          (vowls-bench--profile-tree (profiler-calltree-build log) 40))))))

;;; Waits

(defun vowls-bench--caller ()
  "Return the names of the functions that called the advised one."
  (let ((names nil) (seen nil))
    (mapbacktrace
     (lambda (_evald fun _args _flags)
       (cond ((memq fun '(process-send-string accept-process-output sit-for sleep-for))
              (setq seen t))
             ((and seen (symbolp fun) (< (length names) 6)
                   (not (memq fun '(apply funcall prog1 let let* progn if when))))
              (push (symbol-name fun) names)))))
    (string-join (nreverse names) " < ")))

(when (equal (getenv "VOWLS_BENCH_TRACE_WAITS") "1")
  (dolist (fn '(process-send-string accept-process-output sit-for sleep-for))
    (advice-add fn :around
                (let ((name fn))
                  (lambda (orig &rest args)
                    (let ((start (float-time)))
                      (prog1 (apply orig args)
                        (let ((ms (* 1000 (- (float-time) start))))
                          (when (and vowls-bench-scene (> ms 10))
                            (let ((data (and (eq name 'process-send-string) (stringp (cadr args))
                                             (cadr args))))
                              (vowls-bench-record
                               'wait :fn (symbol-name name) :ms ms
                               :caller (vowls-bench--caller)
                               :bytes (if data (string-bytes data) :null)
                               :method (or (and data (string-match "\"method\":\"\\([^\"]+\\)\"" data)
                                                (match-string 1 data))
                                           :null)
                               :command (format "%s" this-command)
                               :at (* 1000 (- start vowls-bench--scene-start)))))))))))))

;;; Readiness

(defun vowls-bench--descendants ()
  "Return the PIDs of the descendants of this Emacs.
On Linux they are read from the children files of /proc, which is
cheap; elsewhere from the attributes of every process."
  (if (file-readable-p (format "/proc/%d/task" (emacs-pid)))
      (let ((result nil) (queue (list (emacs-pid))))
        (while queue
          (let ((pid (pop queue)))
            (dolist (task (ignore-errors (directory-files (format "/proc/%d/task" pid) nil "\\`[0-9]+\\'")))
              (with-temp-buffer
                (ignore-errors (insert-file-contents (format "/proc/%d/task/%s/children" pid task)))
                (dolist (child (split-string (buffer-string)))
                  (let ((n (string-to-number child)))
                    (unless (memq n result)
                      (push n result)
                      (push n queue))))))))
        result)
    (let* ((attrs (mapcar (lambda (pid) (cons pid (process-attributes pid)))
                          (list-system-processes)))
           (mine (list (emacs-pid))) (changed t))
      (while changed
        (setq changed nil)
        (dolist (a attrs)
          (when (and (memq (alist-get 'ppid (cdr a)) mine) (not (memq (car a) mine)))
            (push (car a) mine)
            (setq changed t))))
      (delq (emacs-pid) mine))))

(defun vowls-bench--cpu-time (pid)
  "Return the CPU seconds PID has used, or nil when it is gone."
  (if (file-readable-p (format "/proc/%d/stat" pid))
      (with-temp-buffer
        (when (ignore-errors (insert-file-contents (format "/proc/%d/stat" pid)) t)
          (let ((fields (split-string (substring (buffer-string)
                                                 (1+ (or (cl-position ?\) (buffer-string) :from-end t) 0))))))
            ;; utime and stime are fields 14 and 15, in clock ticks of 1/100 s.
            (/ (+ (string-to-number (nth 11 fields)) (string-to-number (nth 12 fields))) 100.0))))
    (let ((a (process-attributes pid)))
      (and a (+ (float-time (alist-get 'utime a)) (float-time (alist-get 'stime a)))))))

(defun vowls-bench--wait-quiet (window windows threshold min-elapsed max-elapsed then)
  "Call THEN with the seconds waited once the server processes stay idle.
The CPU time of the descendants of this Emacs is summed per process, so
a child that exits does not lower the total.  Idle means less than
THRESHOLD seconds of CPU in each of WINDOWS consecutive WINDOW second
windows, after at least MIN-ELAPSED seconds.  THEN is also called after
MAX-ELAPSED seconds when MAX-ELAPSED is non-nil."
  (let ((start (float-time)) (seen (make-hash-table)) (quiet 0))
    (cl-labels ((delta ()
                  (let ((sum 0.0))
                    (dolist (pid (vowls-bench--descendants))
                      (when-let* ((cpu (vowls-bench--cpu-time pid)))
                        (setq sum (+ sum (max 0 (- cpu (gethash pid seen 0.0)))))
                        (puthash pid cpu seen)))
                    sum))
                (poll ()
                  (setq quiet (if (< (delta) threshold) (1+ quiet) 0))
                  (let ((elapsed (- (float-time) start)))
                    (if (or (and (>= elapsed min-elapsed) (>= quiet windows))
                            (and max-elapsed (>= elapsed max-elapsed)))
                        (funcall then elapsed)
                      (run-at-time window nil #'poll)))))
      ;; The first poll only takes the baseline of the CPU times.
      (delta)
      (run-at-time window nil #'poll))))

(defun vowls-bench--wait-ready (then)
  "Call THEN once the server has finished indexing.
Ready means less than 0.05 s of CPU in each of 5 consecutive 1 s
windows, after at least 15 s, or at once without a server."
  (vowls-bench--wait-quiet
   1 5 0.05 (if (equal vowls-bench-client "none") 0 15) 240
   (lambda (elapsed)
     (vowls-bench-record 'ready :elapsed (* 1000 elapsed))
     ;; A server that is still busy would be measured while it indexes.
     (if (< elapsed 240)
         (funcall then)
       (vowls-bench-record 'not-ready :elapsed (* 1000 elapsed))
       (kill-emacs 3)))))

;;; Scenes

(defun vowls-bench-visit (file &optional regexp)
  "Return a step that visits FILE in the target and moves after REGEXP."
  (lambda (_scheduled)
    (switch-to-buffer (find-file-noselect (expand-file-name file vowls-bench-target)))
    (funcall vowls-bench-client-connect)
    (goto-char (point-min))
    (when regexp (re-search-forward regexp))))

(defun vowls-bench--run-steps (steps then)
  "Run STEPS ((SECONDS . FUNCTION) ...) at their scheduled times, then THEN.
Each time is cumulative from the first step, so a late step does not
shift the ones after it.  THEN runs 1 s after every injected key has
finished and the operation in flight has shown its results, or 90 s
after the last step when the results never come.  Keys that stay
pending for 15 s while no key finishes and none waits in
`unread-command-events' are counted as lost."
  (let ((t0 (float-time)) (acc 0.0))
    (dolist (s steps)
      (setq acc (+ acc (car s)))
      (let ((at (+ t0 acc)) (f (cdr s)))
        (run-at-time (- at (float-time)) nil (lambda () (funcall f at)))))
    (run-at-time (+ acc 1.0) nil
                 (lambda ()
                   (let ((deadline (+ t0 acc 90.0)))
                     (cl-labels ((check ()
                                   (if (and (or unread-command-events
                                                vowls-bench--operation
                                                (and vowls-bench--pending
                                                     (< (- (float-time) vowls-bench--last-finish) 15)))
                                            (< (float-time) deadline))
                                       (run-at-time 0.5 nil #'check)
                                     (run-at-time 1.0 nil then))))
                       (check)))))))

(defvar vowls-bench--expected-text nil
  "(BUFFER . STRING) the scene expects to find typed into BUFFER.")

(defvar vowls-bench--expected-format nil
  "(BUFFER . STRING) the scene expects to find in BUFFER once it is formatted.")

(defun vowls-bench-expect-text (string)
  "Return a step that expects STRING to be typed into the selected window's buffer."
  (lambda (_scheduled)
    (setq vowls-bench--expected-text (cons (window-buffer (selected-window)) string))))

(defun vowls-bench-insert-unformatted (string formatted)
  "Return a step that inserts STRING at the top of the selected window's buffer.
FORMATTED is how STRING reads once the buffer is formatted, which the
end of the scene looks for."
  (lambda (_scheduled)
    (with-current-buffer (window-buffer (selected-window))
      (save-excursion
        (goto-char (point-min))
        (insert string "\n"))
      (setq vowls-bench--expected-format (cons (current-buffer) formatted)))))

(defun vowls-bench--buffer-contains (expected)
  "Return t if the buffer of EXPECTED, (BUFFER . STRING), contains STRING.
Whitespace may differ, so text that a formatter reindented still counts.
Return :null when EXPECTED is nil and :false when STRING is missing."
  (cond ((null expected) :null)
        ((with-current-buffer (car expected)
           (save-excursion
             (goto-char (point-min))
             (re-search-forward
              (mapconcat #'regexp-quote (split-string (cdr expected) "[[:space:]]+" t)
                         "[[:space:]]*")
              nil t)))
         t)
        (t :false)))

(defun vowls-bench--finish-scene ()
  "Record the stalls, popups and lost keys of the scene that just ended."
  (condition-case err
      (vowls-bench--profile-write)
    (error (message "vowls-bench: profile not written: %S" err)))
  (vowls-bench-close-xref)
  (let ((stalls vowls-bench--stalls))
    (vowls-bench-record
     'scene-end
     :keys-lost (length vowls-bench--pending)
     :buffer-tail
     (if vowls-bench--expected-text
         (with-current-buffer (car vowls-bench--expected-text)
           (buffer-substring-no-properties (max (point-min) (- (point-max) 160)) (point-max)))
       :null)
     :typed-text-present (vowls-bench--buffer-contains vowls-bench--expected-text)
     :formatted (vowls-bench--buffer-contains vowls-bench--expected-format)
     :buffer-head
     (if vowls-bench--expected-format
         (with-current-buffer (car vowls-bench--expected-format)
           (buffer-substring-no-properties (point-min) (min (point-max) (+ (point-min) 160))))
       :null)
     :gc-count (- gcs-done (car vowls-bench--gc-start))
     :gc-ms (* 1000 (- gc-elapsed (cdr vowls-bench--gc-start)))
     :stall-max (* 1000 (apply #'max 0 stalls))
     :stalls-over-50ms (cl-count-if (lambda (x) (> x 0.05)) stalls)
     :stalls-over-100ms (cl-count-if (lambda (x) (> x 0.1)) stalls)
     :popups (length vowls-bench--popups)
     :popup-latencies (vconcat (mapcar (lambda (x) (* 1000 x)) (reverse vowls-bench--popups))))
    (when vowls-bench--operation
      (vowls-bench-record 'operation :name (plist-get vowls-bench--operation :name)
                          :count :null :elapsed :null)
      (setq vowls-bench--operation nil))))

(defvar vowls-bench-scenes nil
  "List of (NAME STEPS-FUNCTION PROFILE...) defined by the scene file.
The scene runs once with each corfu PROFILE, or once with the profile
of the round when it names none.")

(defun vowls-bench--round-profile ()
  "Return the corfu profile of scenes that name none, which alternates by round."
  (if (cl-oddp vowls-bench-round) "default" "aggressive"))

(defun vowls-bench--expand-scenes (scenes)
  "Return SCENES as a list of (NAME STEPS-FUNCTION PROFILE), one per run."
  (cl-loop for (name function . profiles) in scenes
           nconc (cl-loop for p in (or profiles (list (vowls-bench--round-profile)))
                          collect (list name function p))))

(defun vowls-bench--restore (buffer text)
  "Put TEXT back into BUFFER, so the next scene starts from the same text."
  (with-current-buffer buffer
    (unless (string= text (buffer-substring-no-properties (point-min) (point-max)))
      (with-temp-buffer
        (insert text)
        (let ((source (current-buffer)))
          (with-current-buffer buffer
            (replace-buffer-contents source))))
      (set-buffer-modified-p nil))))

(defun vowls-bench--run-scenes (scenes)
  "Replay SCENES one after another, then quit."
  (if (null scenes)
      (progn
        (dolist (b (buffer-list)) (with-current-buffer b (set-buffer-modified-p nil)))
        (vowls-bench-record 'done)
        (kill-emacs 0))
    (let* ((scene (car scenes))
           (buffer (find-buffer-visiting
                    (expand-file-name (car vowls-bench-first-file) vowls-bench-target)))
           (text (with-current-buffer buffer
                   (buffer-substring-no-properties (point-min) (point-max)))))
      (vowls-bench-use-corfu (nth 2 scene))
      ;; Let the server finish the work the previous scene left, so that
      ;; it does not slow this scene down.
      (vowls-bench--wait-quiet
       0.5 3 0.05 0 30
       (lambda (elapsed)
         ;; Start the stall timer afresh, so the work done before the
         ;; scene (waiting, the warm-up) is not counted in it.
         (setq vowls-bench--tick-last nil)
         (setq vowls-bench-scene (car scene)
               vowls-bench--gc-start (cons gcs-done gc-elapsed)
               vowls-bench--scene-start (float-time)
               vowls-bench--expected-text nil vowls-bench--expected-format nil
               vowls-bench--stalls nil vowls-bench--popups nil
               vowls-bench--pending nil vowls-bench--last-key-time nil)
         (vowls-bench-record 'settle :elapsed (* 1000 elapsed))
         (vowls-bench--profile-start)
         (vowls-bench--run-steps
          (funcall (nth 1 scene))
          (lambda ()
            (vowls-bench--finish-scene)
            (setq vowls-bench-scene nil)
            (vowls-bench--restore buffer text)
            (vowls-bench--run-scenes (cdr scenes)))))))))

(load (getenv "VOWLS_BENCH_SCENES") nil t)

(defvar vowls-bench-warm-up-function nil
  "Function called once the server is ready, before the scenes.")

(defvar vowls-bench-scene-names
  (and (getenv "VOWLS_BENCH_SCENE_NAMES")
       (split-string (getenv "VOWLS_BENCH_SCENE_NAMES") "," t))
  "Names of the scenes to replay; all scenes when nil.")

(defun vowls-bench-main ()
  "Open the first file, wait for the server, and replay the scenes."
  (set-frame-parameter nil 'fullscreen 'maximized)
  (when (equal vowls-bench-input "xdotool")
    (call-process "xdotool" nil nil nil "windowactivate" "--sync"
                  (frame-parameter nil 'outer-window-id)))
  (vowls-bench-record 'start :emacs emacs-version
                      :features (or vowls-bench-client-features :null))
  (funcall (vowls-bench-visit (car vowls-bench-first-file) (cdr vowls-bench-first-file)) nil)
  (vowls-bench--wait-ready
   (lambda ()
     (when vowls-bench-warm-up-function (funcall vowls-bench-warm-up-function))
     (vowls-bench--run-scenes
      (vowls-bench--expand-scenes
       (if vowls-bench-scene-names
           (seq-filter (lambda (s) (member (car s) vowls-bench-scene-names)) vowls-bench-scenes)
         vowls-bench-scenes))))))

(run-at-time 1 nil #'vowls-bench-main)

;;; bench.el ends here
