;;; vowls-completion.el --- Completion that never waits for the servers  -*- lexical-binding: t; -*-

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

;; `vowls-completion-at-point' returns at once with the candidates it
;; already has.  A completion session spans the input that starts at
;; the same place and grows from the input the session started with.
;; Within a session the latest answer of each server is filtered
;; locally, also when the server said it is incomplete, and a new
;; request is sent only when an answer is incomplete or missing, at
;; most one per server at a time.  When an answer arrives, the popup is
;; redrawn: `vowls-completion-refresh-function' calls corfu by default.
;;
;; vowls filters and sorts the candidates itself, by a fuzzy score of
;; the input against each `filterText' and then by `sortText', and the
;; category `vowls' uses the `vowls-passthrough' completion style so
;; the UI does not filter them again.

;;; Code:

(require 'cl-lib)
(require 'vowls-route)

(defcustom vowls-completion-wait 0.3
  "Seconds an explicit completion waits for the first answer.
Only `completion-at-point' and similar commands wait, and only while
no input arrives; automatic completion never waits."
  :type 'number
  :group 'vowls
  :package-version '(vowls . "0.2.0"))

(defcustom vowls-completion-resolve-prefetch 10
  "Number of the first candidates resolved in advance.
They are resolved once typing pauses for `vowls-completion-requery-delay'
seconds after an answer arrives."
  :type 'natnum
  :group 'vowls
  :package-version '(vowls . "0.2.0"))

(defcustom vowls-completion-requery-delay 0.3
  "Seconds without typing before an incomplete answer is asked again.
While typing goes on, the previous answer is filtered locally."
  :type 'number
  :group 'vowls
  :package-version '(vowls . "0.2.0"))

(defcustom vowls-completion-refresh-function #'vowls-completion-refresh-corfu
  "Function called in the buffer when new candidates arrive.
It is called with no arguments and redraws the completion UI."
  :type 'function
  :group 'vowls
  :package-version '(vowls . "0.2.0"))

(defcustom vowls-completion-explicit-commands
  '(completion-at-point complete-symbol corfu-complete indent-for-tab-command)
  "Commands that call the capf explicitly and wait for the first answer."
  :type '(repeat symbol)
  :group 'vowls
  :package-version '(vowls . "0.2.0"))

(defvar-local vowls--completion-session nil
  "The completion session of the current buffer.")

(defvar vowls--session-schema nil
  "Slot layout signature of `vowls--session' and `vowls--answer'.")

(cl-defstruct (vowls--session (:constructor vowls--session-create)
                              (:copier nil))
  "Candidates of one completion field."
  (schema vowls--session-schema :read-only t)
  buffer
  (beg nil :documentation "Marker at the start of the field.")
  (end nil :documentation "Marker at the end of the field, when after point.")
  (start-input "" :documentation "Input when the session started.")
  (answers nil :documentation "Alist of (SERVER . ANSWER) of the latest answers.")
  (inflight nil :documentation "Alist of (SERVER . TOKEN) of requests in flight.")
  (first-answer nil :documentation "Resolver of the explicit completion wait.")
  (generation 0 :documentation "Incremented when the answers change.")
  (filtered nil :documentation "(GENERATION INPUT . CANDIDATES) of the last filtering.")
  (resolved (make-hash-table :test #'eq) :documentation "Map items to their resolved items.")
  (timer nil :documentation "Timer that asks again for incomplete answers.")
  (prefetch-timers nil :documentation "Alist of (SERVER . TIMER) resolving the first candidates.")
  (prefetch-tokens nil :documentation "Alist of (ITEM . TOKEN) for in-flight prefetch resolves.")
  (retries nil :documentation "Alist of (SERVER INPUT . COUNT) of server-cancelled retries."))

(cl-defstruct (vowls--answer (:constructor vowls--answer-create)
                             (:copier nil))
  "The answer of one server."
  input incomplete candidates version line line-start line-text)

(setq vowls--session-schema
      (cons (mapcar #'car (cl-struct-slot-info 'vowls--session))
            (mapcar #'car (cl-struct-slot-info 'vowls--answer))))

(defun vowls--session-valid-p (session)
  "Return non-nil when the struct layout of SESSION is current."
  (and (recordp session)
       (= (length session) (length (car vowls--session-schema)))
       (eq (aref session 0) 'vowls--session)
       (equal (aref session 1) vowls--session-schema)))

(defun vowls--answer-valid-p (answer)
  "Return non-nil when the struct layout of ANSWER is current."
  (and (recordp answer)
       (= (length answer) (length (cdr vowls--session-schema)))
       (eq (aref answer 0) 'vowls--answer)))

(cl-defmethod cl-print-object :around ((session vowls--session) stream)
  "Print an outdated SESSION without reading missing struct slots."
  (if (vowls--session-valid-p session)
      (cl-call-next-method)
    (princ "#<stale vowls--session>" stream)))

(cl-defmethod cl-print-object :around ((answer vowls--answer) stream)
  "Print an outdated ANSWER without reading missing struct slots."
  (if (vowls--answer-valid-p answer)
      (cl-call-next-method)
    (princ "#<stale vowls--answer>" stream)))

(defun vowls--session-reset-stale (session)
  "Cancel any timer and unset any marker in an outdated SESSION."
  (when (recordp session)
    (dotimes (i (1- (length session)))
      (let ((val (aref session (1+ i))))
        (cond
         ((timerp val) (cancel-timer val))
         ((markerp val) (set-marker val nil))
         ((consp val)
          (while (consp val)
            (let ((entry (car val)))
              (when (and (consp entry) (timerp (cdr entry)))
                (cancel-timer (cdr entry))))
            (setq val (cdr val)))))))))

(defun vowls--current-session ()
  "Return `vowls--completion-session' if the layout is current, or nil.
Clear and release a session left over from an older struct layout."
  (when-let* ((session vowls--completion-session))
    (if (vowls--session-valid-p session)
        session
      (setq vowls--completion-session nil)
      (vowls--session-reset-stale session)
      nil)))

(defconst vowls--completion-kinds
  [nil text method function constructor field variable class interface module
       property unit value enum keyword snippet color file reference folder
       enum-member constant struct event operator type-parameter]
  "Symbols of the LSP CompletionItemKind values, for `:company-kind'.")


;;; Filtering

(defun vowls--fuzzy-regexp (input)
  "Return a regexp matching strings with the characters of INPUT in order."
  (mapconcat (lambda (c) (regexp-quote (char-to-string c))) input ".*"))

(defun vowls--fuzzy-score (input string)
  "Return the score of STRING for INPUT, higher is better, or nil.
The characters of INPUT must appear in STRING in order, ignoring case."
  (let ((ilen (length input)) (slen (length string)))
    (cond
     ((= ilen 0) 0)
     ;; Equal scores leave the order to the `sortText' of the server.
     ((string= input string) 1100)
     ((string-prefix-p input string) 1000)
     ((string-prefix-p input string t) 900)
     (t
      (let ((i 0) (j 0) (score 0) (prev -2))
        (while (and (< i ilen) (< j slen))
          (let ((ic (aref input i)) (sc (aref string j)))
            (when (= (downcase ic) (downcase sc))
              (setq score (+ score
                             (cond ((= j (1+ prev)) 8)
                                   ((or (= j 0) (memq (aref string (1- j)) '(?_ ?- ?: ?.))
                                        (and (/= sc (downcase sc))
                                             (= (aref string (1- j)) (downcase (aref string (1- j))))))
                                    6)
                                   (t (- (min 5 (- j prev 1)))))))
              (setq prev j i (1+ i))))
          (setq j (1+ j)))
        (when (= i ilen) (+ 500 (min 300 score))))))))

(defconst vowls--fuzzy-regexp-max-length 32
  "Length of the longest filter text `vowls--fuzzy-regexp' is matched with.
The regexp backtracks too much on longer ones that do not match.")

(defun vowls--session-candidates (session input)
  "Return the candidates of SESSION filtered and sorted for INPUT."
  (let ((cache (vowls--session-filtered session))
        (generation (vowls--session-generation session)))
    (if (and cache (= (car cache) generation) (equal (cadr cache) input))
        (cddr cache)
      (let* ((regexp (and (> (length input) 0) (vowls--fuzzy-regexp input)))
             (case-fold-search t)
             (scored nil))
        ;; New servers are at the front of the answers.  Go through them from
        ;; the oldest, so that equal candidates keep the order they came in.
        (dolist (entry (reverse (vowls--session-answers session)))
          (dolist (c (vowls--answer-candidates (cdr entry)))
            (let ((filter (get-text-property 0 'vowls-filter c)))
              (when (or (null regexp)
                        (> (length filter) vowls--fuzzy-regexp-max-length)
                        (string-match-p regexp filter))
                (when-let* ((score (vowls--fuzzy-score input filter)))
                  (push (cons score c) scored))))))
        (let ((sorted (mapcar #'cdr
                              (sort (nreverse scored)
                                    (lambda (a b)
                                      (or (> (car a) (car b))
                                          (and (= (car a) (car b))
                                               (string< (get-text-property 0 'vowls-sort (cdr a))
                                                        (get-text-property 0 'vowls-sort (cdr b))))))))))
          (setf (vowls--session-filtered session) (cons generation (cons input sorted)))
          sorted)))))

(defun vowls--highlight (input)
  "Return a function that highlights the characters of INPUT in a candidate."
  (lambda (candidate)
    (let ((string (copy-sequence candidate))
          (filter (or (get-text-property 0 'vowls-filter candidate) candidate))
          (i 0) (j 0))
      (when (string= filter string)
        (while (and (< i (length input)) (< j (length string)))
          (when (= (downcase (aref input i)) (downcase (aref string j)))
            (add-face-text-property j (1+ j) 'completions-common-part nil string)
            (setq i (1+ i)))
          (setq j (1+ j))))
      string)))

(defun vowls-passthrough-try-completion (string table pred point)
  "Extend STRING at POINT with the common prefix of TABLE with PRED.
Keep the input when fuzzy matches share a different prefix."
  (let* ((completion-ignore-case t)
         (try (try-completion "" table pred))
         (newstr (or (and (stringp try) try) "")))
    (if (string-prefix-p string newstr t)
        (cons newstr (length newstr))
      (cons string point))))

(defun vowls-passthrough-all-completions (string table pred point)
  "Return the candidates of TABLE with PRED as vowls filtered them.
STRING and POINT give the input, used to highlight the candidates."
  (let ((completion-ignore-case t))
    (when (bound-and-true-p completion-lazy-hilit)
      (setq completion-lazy-hilit-fn (vowls--highlight (substring string 0 point))))
    (all-completions "" table pred)))

(add-to-list 'completion-styles-alist
             '(vowls-passthrough vowls-passthrough-try-completion
                                 vowls-passthrough-all-completions
                                 "Use the candidates as vowls filtered them."))

(add-to-list 'completion-category-defaults '(vowls (styles vowls-passthrough)))


;;; Requests

(defun vowls--completion-bounds ()
  "Return (BEG . END) of the symbol being completed at point."
  (save-excursion
    (let ((end (progn (skip-syntax-forward "w_") (point)))
          (beg (progn (skip-syntax-backward "w_") (point))))
      (cons beg end))))

(defun vowls--item-candidate (item server)
  "Return the candidate string of the LSP completion ITEM from SERVER, or nil."
  (let ((raw (plist-get item :label)))
    (when (stringp raw)
      (let ((label (string-trim raw)))
        (unless (string-empty-p label)
          (let* ((raw-filter (plist-get item :filterText))
                 (filter (if (and (stringp raw-filter) (not (string-empty-p raw-filter)))
                             raw-filter
                           label))
                 (raw-sort (plist-get item :sortText))
                 (sort-text (if (stringp raw-sort) raw-sort label)))
            (propertize label
                        'vowls-item item 'vowls-server server
                        'vowls-filter filter
                        'vowls-sort sort-text)))))))

(defun vowls--trigger-kind (input server)
  "Return the CompletionContext for INPUT sent to SERVER."
  (let* ((triggers (append (vowls-server-capable server :completionProvider :triggerCharacters) nil))
         (before (and (string-empty-p input) (char-before)
                      (char-to-string (char-before)))))
    (if (and before (member before triggers))
        (list :triggerKind 2 :triggerCharacter before)
      (list :triggerKind 1))))

(defun vowls--session-input (session)
  "Return the input of SESSION in its buffer, or nil if point left the field."
  (let ((beg (vowls--session-beg session)))
    (when (and (eq (marker-buffer beg) (current-buffer))
               (<= beg (point)))
      (let ((input (buffer-substring-no-properties beg (point))))
        (when (string-match-p "\\`\\(?:\\sw\\|\\s_\\)*\\'" input)
          input)))))

(defun vowls--session-live-p (session)
  "Return non-nil if SESSION is the current session of its buffer."
  (and (vowls--session-valid-p session)
       (buffer-live-p (vowls--session-buffer session))
       (eq session (buffer-local-value 'vowls--completion-session
                                       (vowls--session-buffer session)))))

(defconst vowls--completion-visible 10
  "Number of the first candidates whose change makes the popup redraw.")

(defconst vowls--completion-max-retries 3
  "Maximum number of consecutive server-cancelled retries per input.")

(defun vowls--completion-request (session server input)
  "Ask SERVER for the candidates of SESSION for INPUT."
  (let* ((token (vowls-token-create))
         (buffer (current-buffer))
         (version (vowls-snapshot))
         (params (vowls-position-params server))
         (line (plist-get (plist-get params :position) :line))
         (line-start (save-restriction (widen) (line-beginning-position)))
         (line-text (save-restriction
                      (widen)
                      (buffer-substring-no-properties line-start (line-end-position)))))
    (setf (alist-get server (vowls--session-inflight session)) token)
    (vow-then
     (vowls-request server :textDocument/completion
                    (append params
                            (list :context
                                  (if (assq server (vowls--session-answers session))
                                      (list :triggerKind 3)
                                    (vowls--trigger-kind input server))))
                    :token token)
     (lambda (result)
       (if (not (vowls--session-live-p session))
           (vowls-release-snapshot version buffer)
         (with-current-buffer buffer
           (setf (alist-get server (vowls--session-inflight session) nil 'remove) nil
                 (alist-get server (vowls--session-retries session) nil 'remove) nil)
           (when-let* ((old (alist-get server (vowls--session-answers session))))
             (vowls-release-snapshot (vowls--answer-version old) buffer))
           (let* ((items (if (vectorp result) result (plist-get result :items)))
                  (incomplete (and (listp result) (eq (plist-get result :isIncomplete) t)))
                  (now (or (vowls--session-input session) ""))
                  (before (seq-take (vowls--session-candidates session now)
                                    vowls--completion-visible)))
             (setf (alist-get server (vowls--session-answers session))
                   (vowls--answer-create
                    :input input :incomplete incomplete :version version
                    :line line :line-start line-start :line-text line-text
                    :candidates (delq nil
                                      (mapcar (lambda (item) (vowls--item-candidate item server))
                                              (append items nil)))))
             (cl-incf (vowls--session-generation session))
             (vowls--completion-update session)
             (when-let* ((resolve (vowls--session-first-answer session)))
               (when (or (vowls--session-candidates session now)
                         (and (null (vowls--session-inflight session))
                              (null (vowls--session-timer session))))
                 (funcall resolve t)))
             (vowls--completion-prefetch-later session server)
             ;; Redraw only when the candidates the popup shows changed.
             (unless (and before
                          (equal before (seq-take (vowls--session-candidates session now)
                                                  vowls--completion-visible)))
               (funcall vowls-completion-refresh-function))))))
     (lambda (reason)
       (vowls-release-snapshot version buffer)
       (when (vowls--session-live-p session)
         (with-current-buffer buffer
           (setf (alist-get server (vowls--session-inflight session) nil 'remove) nil)
           ;; The server dropped the request because the document or index
           ;; changed; retry up to `vowls--completion-max-retries' times.
           (when (and (eq (car-safe reason) 'vowls-server-error)
                      (vowls-cancelled-p reason))
             (let* ((now (or (vowls--session-input session) input))
                    (prev (alist-get server (vowls--session-retries session)))
                    (count (if (equal (car prev) now) (cdr prev) 0)))
               (when (< count vowls--completion-max-retries)
                 (setf (alist-get server (vowls--session-retries session))
                       (cons now (1+ count)))
                 (vowls--completion-requery-later session 0.05))))
           (when (and (null (vowls--session-inflight session))
                      (null (vowls--session-timer session)))
             (when-let* ((resolve (vowls--session-first-answer session)))
               (funcall resolve nil)))))))))

(defun vowls--completion-update (session &optional now)
  "Send the requests SESSION needs for the current input.
A server without an answer is asked at once.  An incomplete answer is
asked again for the new input after `vowls-completion-requery-delay'
seconds without typing, or at once when NOW is non-nil."
  (when-let* ((input (vowls--session-input session)))
    (dolist (server (vowls-servers-for :completion))
      (unless (assq server (vowls--session-inflight session))
        (let ((answer (alist-get server (vowls--session-answers session))))
          (cond
           ((null answer)
            (vowls--completion-request session server input))
           ((and (vowls--answer-incomplete answer)
                 (not (equal (vowls--answer-input answer) input)))
            (if now
                (vowls--completion-request session server input)
              (vowls--completion-requery-later session)))))))))

(defun vowls--completion-requery-later (session &optional delay)
  "Ask again for the pending or incomplete answers of SESSION after DELAY."
  (when-let* ((timer (vowls--session-timer session)))
    (cancel-timer timer))
  (let ((buffer (current-buffer)))
    (setf (vowls--session-timer session)
          (run-with-timer
           (or delay vowls-completion-requery-delay) nil
           (lambda ()
             (when (vowls--session-valid-p session)
               (setf (vowls--session-timer session) nil)
               (when (vowls--session-live-p session)
                 (with-current-buffer buffer
                   (vowls--completion-update session t)
                   (unless (vowls--session-inflight session)
                     (when-let* ((resolve (vowls--session-first-answer session)))
                       (funcall resolve nil)))))))))))

(defun vowls--completion-prefetch-later (session server)
  "Resolve the first candidates of SESSION from SERVER once typing pauses."
  (when-let* ((timer (alist-get server (vowls--session-prefetch-timers session))))
    (cancel-timer timer))
  (let ((buffer (current-buffer)))
    (setf (alist-get server (vowls--session-prefetch-timers session))
          (run-with-timer
           vowls-completion-requery-delay nil
           (lambda ()
             (when (vowls--session-valid-p session)
               (setf (alist-get server (vowls--session-prefetch-timers session) nil 'remove) nil)
               (when (and (vowls--session-live-p session) (buffer-live-p buffer))
                 (with-current-buffer buffer
                   (vowls--completion-prefetch session server)))))))))

(defun vowls--completion-prefetch-candidate (session candidate)
  "Prefetch resolution of CANDIDATE within SESSION with an abandon-linked token."
  (let* ((item (get-text-property 0 'vowls-item candidate))
         (resolved (vowls--session-resolved session)))
    (unless (gethash item resolved)
      (let ((token (vowls-token-create)))
        (setf (alist-get item (vowls--session-prefetch-tokens session)) token)
        (vowls-ignore-cancelled
         (vow-finally
          (vowls--completion-resolve candidate resolved token)
          (lambda ()
            (when (eq (alist-get item (vowls--session-prefetch-tokens session)) token)
              (setf (alist-get item (vowls--session-prefetch-tokens session) nil 'remove) nil))))
         #'ignore)))))

(defun vowls--completion-prefetch (session server)
  "Resolve the first candidates of SESSION from SERVER in advance."
  (when (and (> vowls-completion-resolve-prefetch 0)
             (vowls-server-capable-p server :completionProvider :resolveProvider))
    (let ((input (or (vowls--session-input session) "")))
      (cl-loop for c in (vowls--session-candidates session input)
               repeat vowls-completion-resolve-prefetch
               when (eq (get-text-property 0 'vowls-server c) server)
               do (vowls--completion-prefetch-candidate session c)))))

(defun vowls--completion-resolve (candidate resolved &optional token)
  "Return a vow for the resolved item of CANDIDATE, kept in the RESOLVED table.
TOKEN cancels the resolve request."
  (let* ((item (get-text-property 0 'vowls-item candidate))
         (server (get-text-property 0 'vowls-server candidate))
         (probe (gethash item resolved)))
    (cond
     ((vow-p probe) probe)
     (probe (vow-resolved probe))
     ((not (vowls-server-capable-p server :completionProvider :resolveProvider))
      (vow-resolved item))
     (t
      (let (vow)
        (setq vow (vow-then (vowls-request server :completionItem/resolve item :token token)
                            (lambda (r) (puthash item r resolved) r)
                            (lambda (reason)
                              (when (eq (gethash item resolved) vow)
                                (remhash item resolved))
                              (vow-rejected reason))))
        (puthash item vow resolved)
        vow)))))

(defun vowls--completion-session-at (beg)
  "Return the session for the field starting at BEG, starting a new one if needed."
  (let ((session (vowls--current-session))
        (input (buffer-substring-no-properties beg (point))))
    (if (and session
             (= (vowls--session-beg session) beg)
             (string-prefix-p (vowls--session-start-input session) input))
        session
      (when session
        (setq vowls--completion-session nil)
        (vowls--completion-abandon session))
      (setq vowls--completion-session
            (vowls--session-create :buffer (current-buffer)
                                   :beg (copy-marker beg)
                                   :start-input input)))))

(defun vowls--completion-abandon (session &optional keep-item)
  "Cancel the requests and timers of SESSION.
When KEEP-ITEM is non-nil, keep its in-flight prefetch resolve."
  (if (not (vowls--session-valid-p session))
      (vowls--session-reset-stale session)
    (when-let* ((timer (vowls--session-timer session)))
      (cancel-timer timer)
      (setf (vowls--session-timer session) nil))
    (dolist (entry (vowls--session-prefetch-timers session))
      (cancel-timer (cdr entry)))
    (setf (vowls--session-prefetch-timers session) nil)
    (dolist (entry (vowls--session-prefetch-tokens session))
      (unless (eq (car entry) keep-item)
        (vowls-token-cancel (cdr entry))))
    (setf (vowls--session-prefetch-tokens session) nil)
    (dolist (entry (vowls--session-inflight session))
      (vowls-token-cancel (cdr entry)))
    (setf (vowls--session-inflight session) nil)
    (let ((buffer (vowls--session-buffer session)))
      (dolist (entry (vowls--session-answers session))
        (when (vowls--answer-valid-p (cdr entry))
          (vowls-release-snapshot (vowls--answer-version (cdr entry)) buffer))))
    (when-let* ((resolve (vowls--session-first-answer session)))
      (funcall resolve nil))
    (when-let* ((end (vowls--session-end session)))
      (set-marker end nil)
      (setf (vowls--session-end session) nil))
    (when-let* ((beg (vowls--session-beg session)))
      (set-marker beg nil))))

(defun vowls--completion-clear ()
  "Clear and abandon `vowls--completion-session' in the current buffer."
  (when-let* ((session vowls--completion-session))
    (setq vowls--completion-session nil)
    (vowls--completion-abandon session)))


;;; Capf

(defun vowls--completion-table (session)
  "Return the completion table of SESSION."
  (lambda (string pred action)
    (cond
     ((eq action 'metadata)
      '(metadata (category . vowls)
                 (display-sort-function . identity)
                 (cycle-sort-function . identity)))
     ((eq (car-safe action) 'boundaries) nil)
     (t
      (when (vowls--session-valid-p session)
        (let ((candidates (vowls--session-candidates
                           session (or (vowls--session-input session) string))))
          (complete-with-action action candidates string pred)))))))

(defun vowls--completion-annotation (candidate)
  "Return the annotation of CANDIDATE."
  (let* ((item (get-text-property 0 'vowls-item candidate))
         (detail (or (plist-get (plist-get item :labelDetails) :detail)
                     (plist-get item :detail))))
    (when (and detail (not (string-empty-p detail)))
      (concat " " (string-trim (car (split-string detail "\n")))))))

(defun vowls--completion-kind (candidate)
  "Return the kind of CANDIDATE as a symbol."
  (when-let* ((kind (plist-get (get-text-property 0 'vowls-item candidate) :kind)))
    (and (< kind (length vowls--completion-kinds)) (aref vowls--completion-kinds kind))))

(defun vowls--documentation-string (doc)
  "Return the text of the LSP documentation DOC, a string or MarkupContent."
  (cond ((stringp doc) doc)
        ((listp doc) (plist-get doc :value))))

(defun vowls--completion-doc-buffer (session)
  "Return a function that shows the documentation of a candidate of SESSION."
  (lambda (candidate)
    (when (vowls--session-valid-p session)
      (let* ((item (get-text-property 0 'vowls-item candidate))
             (probe (gethash item (vowls--session-resolved session)))
             (resolved (if (and probe (not (vow-p probe))) probe item))
             (doc (vowls--documentation-string (plist-get resolved :documentation)))
             (detail (plist-get resolved :detail)))
        (unless probe
          (vowls--completion-prefetch-candidate session candidate))
        (when (or doc detail)
          (with-current-buffer (get-buffer-create " *vowls doc*")
            (let ((inhibit-read-only t))
              (erase-buffer)
              (when detail (insert detail "\n\n"))
              (when doc (insert doc)))
            (current-buffer)))))))

(defun vowls--snippet-to-text (snippet)
  "Return SNIPPET with its placeholders replaced by their default text."
  (let ((text snippet))
    (while (string-match "\\${[0-9]+|\\([^|}]*\\)|}" text)
      (let ((choice (save-match-data
                      (car (split-string (match-string 1 text) ",")))))
        (setq text (replace-match choice t t text))))
    (while (string-match "\\${[0-9]+:\\([^{}]*\\)}" text)
      (setq text (replace-match (match-string 1 text) t t text)))
    (replace-regexp-in-string
     "\\\\\\([$}]\\)\\|\\$[0-9]+\\|\\${[0-9]+}"
     (lambda (m) (if (string-prefix-p "\\" m) (substring m 1) ""))
     text t t)))

(defun vowls--completion-region (range server answer)
  "Map RANGE from SERVER's completion ANSWER over typing and UI insertion."
  (let* ((start (plist-get range :start))
         (end (plist-get range :end))
         (line (vowls--answer-line answer))
         (changes (vowls--changes-since (vowls--answer-version answer))))
    (when (and (eql (plist-get start :line) line) (eql (plist-get end :line) line)
               (not (eq changes 'lost)))
      (let* ((encoding (vowls-server-position-encoding server))
             (origin (vowls--answer-line-start answer))
             (region (with-temp-buffer
                       (insert (vowls--answer-line-text answer))
                       (goto-char (point-min))
                       (vowls--move-to-column (plist-get start :character) encoding)
                       (let ((beg (+ origin (1- (point)))))
                         (goto-char (point-min))
                         (vowls--move-to-column (plist-get end :character) encoding)
                         (cons beg (+ origin (1- (point)))))))
             (beg (car region))
             (end (cdr region)))
        (pcase-dolist (`(,_ ,pos ,old ,new) changes)
          (when (< pos beg)
            (setq beg (if (<= (+ pos old) beg) (+ beg (- new old)) pos)))
          (when (<= pos end)
            (setq end (+ pos new (max 0 (- end pos old))))))
        (cons beg end)))))

(defun vowls--completion-insert (item server start &optional answer field-end)
  "Apply completion ITEM from SERVER, falling back to START through FIELD-END.
FIELD-END defaults to point.  ANSWER records the original request line."
  (let* ((edit (plist-get item :textEdit))
         (range (or (plist-get edit :range) (plist-get edit :insert)))
         (text (or (plist-get edit :newText) (plist-get item :insertText)
                   (plist-get item :label)))
         (snippet (eql (plist-get item :insertTextFormat) 2))
         (region (if range
                     (if answer (vowls--completion-region range server answer)
                       (vowls-lsp-range-to-region range server))))
         (beg (or (car region) start))
         (end (or (cdr region)
                  (and field-end
                       (if (markerp field-end) (marker-position field-end) field-end))
                  (point))))
    (goto-char beg)
    (delete-region beg end)
    (if (and snippet (bound-and-true-p yas-minor-mode) (fboundp 'yas-expand-snippet))
        (funcall #'yas-expand-snippet text)
      (insert (if snippet (vowls--snippet-to-text text) text)))))

(defun vowls--completion-exit (session &optional field-end)
  "Return the exit function of SESSION, whose field ends at FIELD-END."
  (lambda (candidate status)
    (when (and (memq status '(finished exact sole))
               (vowls--session-valid-p session))
      (when-let* ((item (get-text-property 0 'vowls-item candidate))
                  (server (get-text-property 0 'vowls-server candidate))
                  (start (marker-position (vowls--session-beg session))))
        (let* ((probe (gethash item (vowls--session-resolved session)))
               (resolved (if (and probe (not (vow-p probe))) probe item))
               (buffer (current-buffer))
               (answer (alist-get server (vowls--session-answers session))))
          (vowls--completion-insert resolved server start answer field-end)
          (let ((edits (plist-get resolved :additionalTextEdits))
                (version (and answer (vowls--answer-version answer))))
            (cond
             (edits
              (unless (vowls-apply-text-edits edits server version)
                (message "[vowls] Additional edits for %s conflicted with recent changes"
                         (plist-get resolved :label))))
             ((or (vow-p probe)
                  (and (not probe) (not (plist-member item :additionalTextEdits))
                       (vowls-server-capable-p server :completionProvider :resolveProvider)))
              ;; Apply the edits that resolving brings when they arrive,
              ;; moved over the typing since.
              (let ((version (if version (vowls-retain-snapshot version) (vowls-snapshot))))
                (vowls-ignore-cancelled
                 (vow-finally
                  (vow-then (vowls--completion-resolve candidate (vowls--session-resolved session))
                            (lambda (r)
                              (when-let* ((late (plist-get r :additionalTextEdits)))
                                (when (buffer-live-p buffer)
                                  (with-current-buffer buffer
                                    (unless (vowls-apply-text-edits late server version)
                                      (message "[vowls] Additional edits for %s conflicted with recent changes"
                                               (plist-get r :label))))))))
                  (lambda ()
                    (vowls-release-snapshot version buffer))))))))
          (when-let* ((command (plist-get resolved :command)))
            (vowls-ignore-cancelled
             (vowls--execute-command server (plist-get command :command)
                                     (plist-get command :arguments)))))
        (when (vowls--session-live-p session)
          (setq vowls--completion-session nil)
          (vowls--completion-abandon session item))))))

(defun vowls--after-trigger-p (beg)
  "Return non-nil if the text before BEG is a completion trigger of a server."
  (let ((before (and (> beg (point-min)) (char-to-string (char-before beg)))))
    (and before
         (cl-some (lambda (server)
                    (member before (append (vowls-server-capable
                                            server :completionProvider :triggerCharacters)
                                           nil)))
                  (vowls-servers-for :completion)))))

(defun vowls--completion-prefetch-on-trigger ()
  "Ask for the candidates at point after a trigger character was typed.
The answer is ready when the completion UI asks for it."
  (when (and (characterp last-command-event)
             (vowls--after-trigger-p (point)))
    (let ((beg (car (vowls--completion-bounds)))
          (session (vowls--current-session)))
      (unless (and session
                   (vowls--session-input session)
                   (/= (vowls--session-beg session) beg))
        (vowls--completion-update (vowls--completion-session-at beg))))))

(defun vowls-completion-at-point ()
  "Return the completion of the symbol at point without waiting.
The candidates are those the servers already sent for this field;
missing or incomplete answers are requested and shown when they
arrive."
  (when (vowls-servers-for :completion)
    (pcase-let* ((`(,beg . ,end) (vowls--completion-bounds))
                 (session (vowls--completion-session-at beg)))
      (vowls--completion-update session)
      (when (and (memq this-command vowls-completion-explicit-commands)
                 (null (vowls--session-candidates
                        session (or (vowls--session-input session) "")))
                 (or (vowls--session-inflight session)
                     (vowls--session-timer session)))
        (pcase-let ((`(,vow ,resolve ,_) (vow-with-resolvers)))
          (setf (vowls--session-first-answer session) resolve)
          (unwind-protect
              (condition-case nil
                  (vow-wait-while-no-input vow vowls-completion-wait)
                ((vow-interrupted vow-timeout) nil))
            (setf (vowls--session-first-answer session) nil))))
      (let ((end-marker (vowls--session-end session)))
        (if (< (point) end)
            (if end-marker
                (set-marker end-marker end)
              (setq end-marker (copy-marker end t))
              (setf (vowls--session-end session) end-marker))
          (when end-marker
            (set-marker end-marker nil)
            (setq end-marker nil)
            (setf (vowls--session-end session) nil)))
        (list beg (point) (vowls--completion-table session)
              :annotation-function #'vowls--completion-annotation
              :company-kind #'vowls--completion-kind
              :company-doc-buffer (vowls--completion-doc-buffer session)
              :company-deprecated
              (lambda (c)
                (let ((item (get-text-property 0 'vowls-item c)))
                  (or (eq (plist-get item :deprecated) t)
                      (seq-contains-p (plist-get item :tags) 1))))
              :exit-function (vowls--completion-exit session end-marker)
              ;; After a trigger character, complete whatever the length
              ;; of the input, as Eglot and lsp-mode do.
              :company-prefix-length (and (vowls--after-trigger-p beg) t)
              :exclusive 'no)))))


;;; Corfu

(defvar corfu--input)
(defvar corfu-auto)
(defvar corfu-mode)
(defvar completion-in-region-mode)
(declare-function corfu--exhibit "corfu")
(declare-function corfu-auto--complete-deferred "corfu-auto")
(declare-function yas-expand-snippet "yasnippet")

(defun vowls-completion-refresh-corfu ()
  "Show the candidates that arrived in corfu.
Redraw the popup when it is open, or start automatic completion when
`corfu-auto' is on and point is still in the completion field."
  (let ((session (vowls--current-session)))
    (when (and session
               (bound-and-true-p corfu-mode)
               (eq (window-buffer (selected-window)) (current-buffer))
               (vowls--session-input session))
      (cond
       ((and completion-in-region-mode (fboundp 'corfu--exhibit))
        (setq corfu--input nil)
        (condition-case nil (corfu--exhibit) (error nil)))
       ((and (bound-and-true-p corfu-auto) (fboundp 'corfu-auto--complete-deferred)
             (not (minibufferp)))
        (condition-case nil (corfu-auto--complete-deferred) (error nil)))))))

(defun vowls--completion-setup ()
  "Use vowls completion in the current buffer."
  (add-hook 'completion-at-point-functions #'vowls-completion-at-point nil t)
  (add-hook 'post-self-insert-hook #'vowls--completion-prefetch-on-trigger nil t))

(defun vowls--completion-teardown ()
  "Stop using vowls completion in the current buffer."
  (remove-hook 'completion-at-point-functions #'vowls-completion-at-point t)
  (remove-hook 'post-self-insert-hook #'vowls--completion-prefetch-on-trigger t)
  (vowls--completion-clear))

(dolist (buffer (buffer-list))
  (when (local-variable-p 'vowls--completion-session buffer)
    (with-current-buffer buffer
      (vowls--current-session))))

(provide 'vowls-completion)

;;; vowls-completion.el ends here
