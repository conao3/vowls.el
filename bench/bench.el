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
;;   VOWLS_BENCH_CORFU         `default' or `aggressive'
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
(defvar vowls-bench-corfu (or (getenv "VOWLS_BENCH_CORFU") "default"))
(defvar vowls-bench-target (file-name-as-directory (getenv "VOWLS_BENCH_TARGET")))
(defvar vowls-bench-out (getenv "VOWLS_BENCH_OUT"))
(defvar vowls-bench-round (string-to-number (or (getenv "VOWLS_BENCH_ROUND") "1")))
(defvar vowls-bench-scene nil "Name of the scene being replayed.")

(defun vowls-bench-record (type &rest plist)
  "Append a record of TYPE with PLIST to the output file."
  (let ((record (append (list :type (symbol-name type) :client vowls-bench-client
                              :corfu vowls-bench-corfu :round vowls-bench-round
                              :input vowls-bench-input
                              :scene (or vowls-bench-scene :null))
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
(pcase vowls-bench-corfu
  ("default" (setq corfu-auto t))
  ("aggressive" (setq corfu-auto t corfu-auto-delay 0 corfu-auto-prefix 1))
  (other (error "Unknown corfu profile: %s" other)))
(global-corfu-mode 1)

;;; Client

(defvar vowls-bench-client-connect nil
  "Function that connects the current buffer to the client's server.")
(defvar vowls-bench-client-features nil
  "Plist of the client's features that are enabled, recorded once.")

(load (expand-file-name (format "clients/%s" vowls-bench-client) vowls-bench-dir) nil t)

;;; Main-thread stalls

(defvar vowls-bench--tick-last nil)
(defvar vowls-bench--stalls nil "Delays of the 10 ms timer in seconds.")
(run-with-timer 0 0.01 (lambda ()
                         (let ((now (float-time)))
                           (when vowls-bench--tick-last
                             (push (- now vowls-bench--tick-last 0.01) vowls-bench--stalls))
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
            (lambda (&rest _)
              (when vowls-bench--last-key-time
                (push (- (float-time) vowls-bench--last-key-time) vowls-bench--popups))))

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

;;; Readiness

(defun vowls-bench--wait-ready (then)
  "Call THEN once the server processes stay idle.
The CPU time of the descendants of this Emacs is summed per process, so
a child that exits does not lower the total.  Ready means less than
0.25 s of CPU in each of 3 consecutive 5 s windows, after at least 30 s."
  (let ((start (float-time)) (seen (make-hash-table)) (quiet 0))
    (cl-labels ((delta ()
                  (let* ((attrs (mapcar (lambda (pid) (cons pid (process-attributes pid)))
                                        (list-system-processes)))
                         (mine (list (emacs-pid))) (changed t) (sum 0.0))
                    (while changed
                      (setq changed nil)
                      (dolist (a attrs)
                        (when (and (memq (alist-get 'ppid (cdr a)) mine) (not (memq (car a) mine)))
                          (push (car a) mine)
                          (setq changed t))))
                    (dolist (a attrs)
                      (when (and (memq (car a) mine) (/= (car a) (emacs-pid)))
                        (let ((cpu (+ (float-time (alist-get 'utime (cdr a)))
                                      (float-time (alist-get 'stime (cdr a))))))
                          (setq sum (+ sum (max 0 (- cpu (gethash (car a) seen 0.0)))))
                          (puthash (car a) cpu seen))))
                    sum))
                (poll ()
                  (setq quiet (if (< (delta) 0.25) (1+ quiet) 0))
                  (if (and (> (- (float-time) start) 30) (>= quiet 3))
                      (progn
                        (vowls-bench-record 'ready :elapsed (* 1000 (- (float-time) start)))
                        (funcall then))
                    (run-at-time 5 nil #'poll))))
      (poll))))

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
shift the ones after it.  THEN runs 3 s after every injected key has
finished and the operation in flight has shown its results, or 120 s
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
                   (let ((deadline (+ t0 acc 120.0)))
                     (cl-labels ((check ()
                                   (if (and (or unread-command-events
                                                vowls-bench--operation
                                                (and vowls-bench--pending
                                                     (< (- (float-time) vowls-bench--last-finish) 15)))
                                            (< (float-time) deadline))
                                       (run-at-time 0.5 nil #'check)
                                     (run-at-time 3.0 nil then))))
                       (check)))))))

(defvar vowls-bench--expected-text nil
  "(BUFFER . STRING) the scene expects to find typed into BUFFER.")

(defun vowls-bench-expect-text (string)
  "Return a step that expects STRING to be typed into the selected window's buffer."
  (lambda (_scheduled)
    (setq vowls-bench--expected-text (cons (window-buffer (selected-window)) string))))

(defun vowls-bench--finish-scene ()
  "Record the stalls, popups and lost keys of the scene that just ended."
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
     :typed-text-present
     (if vowls-bench--expected-text
         (if (with-current-buffer (car vowls-bench--expected-text)
               (save-excursion
                 (goto-char (point-min))
                 (search-forward (cdr vowls-bench--expected-text) nil t)))
             t :false)
       :null)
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
  "List of (NAME . STEPS-FUNCTION) defined by the scene file.")

(defun vowls-bench--run-scenes (scenes)
  "Replay SCENES one after another, then quit."
  (if (null scenes)
      (progn
        (dolist (b (buffer-list)) (with-current-buffer b (set-buffer-modified-p nil)))
        (vowls-bench-record 'done)
        (kill-emacs 0))
    (let ((scene (car scenes)))
      (setq vowls-bench-scene (car scene)
            vowls-bench--expected-text nil
            vowls-bench--stalls nil vowls-bench--popups nil
            vowls-bench--pending nil vowls-bench--last-key-time nil)
      (vowls-bench--run-steps
       (funcall (cdr scene))
       (lambda ()
         (vowls-bench--finish-scene)
         (setq vowls-bench-scene nil)
         (vowls-bench--run-scenes (cdr scenes)))))))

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
      (if vowls-bench-scene-names
          (seq-filter (lambda (s) (member (car s) vowls-bench-scene-names)) vowls-bench-scenes)
        vowls-bench-scenes)))))

(run-at-time 1 nil #'vowls-bench-main)

;;; bench.el ends here
