;;; vowls-tests.el --- Test definitions for vowls  -*- lexical-binding: t; -*-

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

;; Test definitions for `vowls'.  The tests run fake language servers
;; (test/fake-server.py) that answer with set results after set delays.

;;; Code:

(require 'cort)
(require 'ert)
(require 'vowls)

(defvar vowls-tests--dir
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory of the tests.")

(defvar vowls-tests--python (or (executable-find "python3") "python3"))

(defvar vowls-tests--remote nil
  "Remote prefix of the files of the tests, or nil for local files.")

(defvar vowls-tests--wait-for-open t
  "Non-nil when the file fixture should wait for all servers to open it.")

(defun vowls-tests--contact (&rest config)
  "Return the contact of a fake server with CONFIG, a plist of its settings."
  (list vowls-tests--python (expand-file-name "fake-server.py" vowls-tests--dir)
        (json-serialize (or config '(:name "fake")) :false-object :json-false)))

(defun vowls-tests--wait (vow &optional seconds)
  "Return the value of VOW within SECONDS."
  (vow-wait vow (or seconds 10)))

(defun vowls-tests--wait-until (predicate &optional seconds)
  "Wait until PREDICATE returns non-nil, at most SECONDS; return its value."
  (let* ((timeout (or seconds 10))
         (deadline (+ (float-time) timeout))
         value)
    (while (and (not (setq value (funcall predicate))) (< (float-time) deadline))
      (accept-process-output nil 0.01))
    (or value
        (funcall predicate)
        (error "Timed out after %ss waiting for %S" timeout predicate))))

(defun vowls-tests--references-object-p (object target &optional seen)
  "Return non-nil if OBJECT transitively references TARGET."
  (let ((seen (or seen (make-hash-table :test #'eq))))
    (cond
     ((eq object target) t)
     ((gethash object seen) nil)
     ((consp object)
      (puthash object t seen)
      (or (vowls-tests--references-object-p (car object) target seen)
          (vowls-tests--references-object-p (cdr object) target seen)))
     ((or (vectorp object) (closurep object) (recordp object))
      (puthash object t seen)
      (cl-loop for i below (length object)
               unless (and (byte-code-function-p object) (= i 1))
               thereis (vowls-tests--references-object-p (aref object i) target seen))))))

(defmacro vowls-tests--with-buffer (contacts text &rest body)
  "Visit a file with TEXT that the servers of CONTACTS manage, and run BODY.
Point is at the start of the buffer.  The servers are shut down after."
  (declare (indent 2))
  `(let* ((dir (concat vowls-tests--remote (make-temp-file "vowls-test" t)))
          (file (expand-file-name "test.txt" dir))
          (vowls-server-programs (list (cons 'text-mode ,contacts)))
          (vowls-semantic-tokens nil)
          (vowls-inlay-hints nil)
          (buffer nil)
          (unhandled nil)
          (body-ok nil)
          (vow-unhandled-rejection-function
           (lambda (vow) (push (vow-value vow) unhandled))))
     (with-temp-file file (insert ,text))
     (unwind-protect
         (prog1
             (progn
               (setq buffer (find-file-noselect file))
               (with-current-buffer buffer
                 (text-mode)
                 (vowls-ensure)
                 (when vowls-tests--wait-for-open
                   (cl-assert (vowls-tests--wait-until
                               (lambda () (= (length vowls--opened) (length vowls--servers))))))
                 (goto-char (point-min))
                 ,@body))
           (setq body-ok t))
       (unwind-protect
           (when (buffer-live-p buffer)
             (with-current-buffer buffer
               (let ((servers vowls--servers))
                 (unwind-protect
                     (when body-ok
                       (dolist (server vowls--opened)
                         (when (vowls-server-ready-p server)
                           (cl-assert (equal (vowls-tests--server-text server)
                                             (buffer-substring-no-properties (point-min) (point-max)))))))
                   (set-buffer-modified-p nil)
                   (kill-buffer buffer)
                   (dolist (server servers)
                     (ignore-errors (delete-process (vowls--server-process server))))))))
         (delete-directory dir t))
       (accept-process-output nil 0.01)
       (when body-ok
         (cl-assert (null unhandled) nil "Unhandled vow rejections: %S" unhandled)
         (when buffer
           (let ((leaked (cl-remove-if-not
                          (lambda (timer) (vowls-tests--references-object-p timer buffer))
                          (append timer-list timer-idle-list))))
             (cl-assert (null leaked) nil "Leaked timers referencing buffer: %S" leaked)))))))

(defun vowls-tests--server-text (server)
  "Return the text of the current buffer as SERVER sees it."
  (vowls-send-changes)
  (vowls-tests--wait (vowls-request server 'fake/text (list :uri (plist-get (vowls-text-document) :uri)))))

(defun vowls-tests--log (server)
  "Return the log of SERVER: (:methods METHODS :cancelled IDS)."
  (vowls-tests--wait (vowls-request server 'fake/log nil)))

(defun vowls-tests--sync (encoding)
  "Edit a buffer with wide characters and check server sync for ENCODING."
  (vowls-tests--with-buffer (list (vowls-tests--contact :encoding encoding))
      "a😀b\nあいう\n"
    (let ((server (car vowls--servers)))
      (goto-char (point-min))
      (forward-char 2)
      (insert "X")
      (forward-line 1)
      (forward-char 1)
      (delete-char 1)
      (insert "😀😀")
      (goto-char (point-max))
      (insert "end")
      (equal (vowls-tests--server-text server) (buffer-string)))))

(defun vowls-tests--sync-far ()
  "Edit the start and then far after it; return the pending changes as sent."
  (vowls-tests--with-buffer (list (vowls-tests--contact))
      (concat "head\n" (make-string 30000 ?x) "\ntail\n")
    (let ((server (car vowls--servers)))
      (goto-char (point-min))
      (insert "A")
      (goto-char (point-max))
      (insert "Z")
      (list (cl-notany (lambda (c) (eq (nth 2 c) 'full)) vowls--pending-changes)
            (memq #'vowls--before-change before-change-functions)
            (equal (vowls-tests--server-text server) (buffer-string))))))

(cort-deftest vowls/sync-far
  '((:equal (mapcar (lambda (x) (and x t)) (vowls-tests--sync-far)) '(t t t))))

(cort-deftest vowls/sync
  '((:eq (vowls-tests--sync "utf-16") t)
    (:eq (vowls-tests--sync "utf-8") t)
    (:eq (vowls-tests--sync "utf-32") t)))

(defun vowls-tests--cancel ()
  "Cancel a slow request and return its rejection and remaining continuations."
  (vowls-tests--with-buffer (list (vowls-tests--contact :delays '(:textDocument/hover 1.0)))
      "hello\n"
    (let* ((server (car vowls--servers))
           (token (vowls-token-create))
           (vow (vowls-request server :textDocument/hover (vowls-position-params server) :token token))
           (reason nil))
      (vowls-token-cancel token)
      (condition-case err (vowls-tests--wait vow) (vowls-cancelled (setq reason (car err))))
      (list reason
            (length (plist-get (vowls-tests--log server) :cancelled))
            (length (jsonrpc--continuations server))))))

(defun vowls-tests--timeout ()
  "Return the rejection of a request that takes longer than its timeout."
  (vowls-tests--with-buffer (list (vowls-tests--contact :delays '(:textDocument/hover 2.0)))
      "hello\n"
    (let ((server (car vowls--servers)))
      (condition-case err
          (vowls-tests--wait (vowls-request server :textDocument/hover (vowls-position-params server)
                                            :timeout 0.2))
        (vowls-timeout (car err))))))

(cort-deftest vowls/request
  '((:equal (vowls-tests--cancel) '(vowls-cancelled 1 0))
    (:eq (vowls-tests--timeout) 'vowls-timeout)))

(defun vowls-tests--inspector ()
  "Capture real fake-server traffic and exercise the inspector commands."
  (let ((vowls-inspector--messages nil)
        (vowls-inspector-message-limit 50)
        (vowls-events-buffer-size 20000)
        (jsonrpc-event-hook jsonrpc-event-hook)
        (vowls-inspector-record-mode nil))
    (vowls-tests--with-buffer (list (vowls-tests--contact :name "inspector"))
        "demo"
      (let ((server (car vowls--servers)))
        (vowls-tests--wait (vowls-request server 'fake/log nil))
        (cl-assert (null vowls-inspector--messages))
        (vowls-inspector-record-mode 1)
        (vowls-tests--wait (vowls-request server 'fake/log nil))
        (with-current-buffer (jsonrpc-events-buffer server)
          (cl-assert (= 2 (how-many "--> fake/log" (point-min) (point-max)))))
        (let ((entries (ring-elements vowls-inspector--messages)))
          (cl-assert (cl-some (lambda (entry)
                                (string-match-p "--> +request .*fake/log" (car entry)))
                              entries))
          (cl-assert (cl-some (lambda (entry)
                                (and (string-match-p "<-- +response" (car entry))
                                     (string-match-p "\"result\"" (cdr entry))))
                              entries)))
        (vowls-tests--wait
         (vowls-request server 'fake/publish
                        '(:uri "file:///demo.txt" :diagnostics [])))
        (cl-assert
         (cl-some (lambda (entry)
                    (string-match-p "<-- +notification .*textDocument/publishDiagnostics" (car entry)))
                  (ring-elements vowls-inspector--messages)))
        (setq vowls-inspector-message-limit 2)
        (vowls-tests--server-text server)
        (cl-assert (= 2 (ring-length vowls-inspector--messages)))
        (vowls-inspector-record-mode -1)
        (let ((entries (ring-elements vowls-inspector--messages)))
          (vowls-tests--wait (vowls-request server 'fake/log nil))
          (cl-assert (equal entries (ring-elements vowls-inspector--messages))))
        (save-window-excursion
          (unwind-protect
              (progn
                (vowls-inspector)
                (cl-assert (eq (key-binding (kbd "g")) 'revert-buffer))
                (vowls-inspector-filter "FAKE/TEXT")
                (cl-assert (button-at (point)))
                (let ((collapsed (buffer-string)))
                  (call-interactively (key-binding (kbd "RET")))
                  (cl-assert (string-match-p "\"jsonrpc\":" (buffer-string)))
                  (call-interactively (key-binding (kbd "RET")))
                  (cl-assert (equal collapsed (buffer-string))))
                (vowls-inspector-filter "DEMO")
                (cl-assert (string-match-p "1 of 2 messages" (buffer-string)))
                (vowls-inspector-filter "[unmatched")
                (cl-assert (string-match-p "No messages match" (buffer-string)))
                (vowls-inspector-filter "")
                (cl-assert (string-match-p "2 of 2 messages" (buffer-string)))
                (vowls-inspector-clear)
                (cl-assert (null vowls-inspector--messages))
                (cl-assert (string-match-p "No messages recorded" (buffer-string)))
                (call-interactively (key-binding (kbd "q")))
                (cl-assert (not (eq (current-buffer) (get-buffer "*Vowls Inspector*"))))
                t)
            (when-let* ((buffer (get-buffer "*Vowls Inspector*")))
              (kill-buffer buffer))))))))

(cort-deftest vowls/inspector
  '((:eq (vowls-tests--inspector) t)))

(defun vowls-tests--item (label &optional sort)
  "Return a completion item with LABEL and SORT text."
  (list :label label :sortText (or sort label)))

(defun vowls-tests--complete (configs input)
  "Complete INPUT with servers of CONFIGS; return (CANDIDATES REQUESTS).
CANDIDATES are the candidates once the answers arrived, and REQUESTS
the number of completion requests each server received after typing
one more character."
  (vowls-tests--with-buffer (mapcar (lambda (c) (apply #'vowls-tests--contact c)) configs)
      ""
    (insert input)
    (let ((capf (vowls-completion-at-point)))
      (vowls-tests--wait-until
       (lambda () (= (length (vowls--session-answers vowls--completion-session))
                     (length vowls--servers))))
      (let ((candidates (all-completions "" (nth 2 capf))))
        (insert "e")
        (vowls-completion-at-point)
        ;; An incomplete answer is asked again once typing pauses.
        (when-let* ((timer (vowls--session-timer vowls--completion-session)))
          (timer-event-handler timer))
        (vowls-tests--wait-until (lambda () (null (vowls--session-inflight vowls--completion-session))))
        (list (mapcar #'substring-no-properties candidates)
              (mapcar (lambda (s) (cl-count "textDocument/completion"
                                            (plist-get (vowls-tests--log s) :methods)
                                            :test #'equal))
                      vowls--servers))))))

(defun vowls-tests--complete-fast ()
  "Return non-nil if capf returns while a held completion request is in flight."
  (vowls-tests--with-buffer
      (list (vowls-tests--contact :hold ["textDocument/completion"]
                                  :completion (vector (vowls-tests--item "fred"))))
      ""
    (insert "fr")
    (let* ((server (car vowls--servers))
           (capf (vowls-completion-at-point))
           (nonblocking (and capf
                             (null (vowls--session-answers vowls--completion-session))
                             (= (length (vowls--session-inflight vowls--completion-session)) 1))))
      (vowls-tests--release server "textDocument/completion")
      (vowls-tests--wait-until
       (lambda () (= (length (vowls--session-answers vowls--completion-session)) 1)))
      (and nonblocking
           (equal (mapcar #'substring-no-properties (all-completions "" (nth 2 capf)))
                  '("fred"))))))

(defun vowls-tests--stale-completion-session ()
  "Verify outdated `vowls--session' records recover cleanly across a reload."
  (vowls-tests--with-buffer
      (list (vowls-tests--contact
             :completion (vector (vowls-tests--item "fred"))))
      "fr"
    (goto-char (point-max))
    (let* ((server (car vowls--servers))
           (m1 (copy-marker (point-min)))
           (t1 (run-with-timer 60 nil #'ignore))
           (t2 (run-with-timer 60 nil #'ignore))
           (stale-ans (record 'vowls--answer "" t))
           ;; Shorter struct from an older layout (slot 4 is an alist, not a string).
           (stale-short (record 'vowls--session (current-buffer) m1 ""
                                (list (cons server stale-ans))
                                nil nil 1 (cons 1 "") nil 150 t1
                                (list (cons server t2))))
           ;; Same total length as current struct, but slot 1 is a buffer, not schema.
           (stale-same-len (apply #'record 'vowls--session (current-buffer)
                                  (make-list (- (length (car vowls--session-schema)) 2)
                                             nil)))
           (printed (list (cl-prin1-to-string stale-short)
                          (cl-prin1-to-string stale-ans)
                          (cl-prin1-to-string stale-same-len)))
           (closures (list (vowls--session-live-p stale-short)
                           (funcall (vowls--completion-table stale-short) "fr" nil t)
                           (funcall (vowls--completion-doc-buffer stale-short) "fred")
                           (funcall (vowls--completion-exit stale-short) "fred" 'finished))))
      (setq vowls--completion-session stale-short)
      (let* ((capf (vowls-completion-at-point))
             (cleaned (and (not (memq t1 timer-list))
                           (not (memq t2 timer-list))
                           (null (marker-buffer m1))
                           (vowls--session-valid-p vowls--completion-session))))
        (vowls-tests--wait-until
         (lambda () (= (length (vowls--session-answers vowls--completion-session)) 1)))
        (let ((cands (mapcar #'substring-no-properties (all-completions "" (nth 2 capf)))))
          (vowls--completion-clear)
          (setq vowls--completion-session stale-same-len)
          (vowls--detach-server server t)
          (list printed
                closures
                cleaned
                cands
                vowls--completion-session))))))

(cort-deftest vowls/completion
  '((:eq (vowls-tests--complete-fast) t)
    (:equal (vowls-tests--stale-completion-session)
            '(("#<stale vowls--session>" "#<stale vowls--answer>" "#<stale vowls--session>")
              (nil nil nil nil)
              t
              ("fred")
              nil))
    ;; Two servers: candidates of both, sorted by score then sortText.
    (:equal (nth 0 (vowls-tests--complete
                    (list (list :completion (vector (vowls-tests--item "frame" "2")
                                                    (vowls-tests--item "xfr")))
                          (list :completion (vector (vowls-tests--item "fred" "1"))))
                    "fr"))
            '("fred" "frame" "xfr"))
    ;; A complete answer is filtered locally: no new request when typing on.
    (:equal (nth 1 (vowls-tests--complete
                    (list (list :completion (vector (vowls-tests--item "fred"))))
                    "fr"))
            '(1))
    ;; An incomplete answer is asked again for the longer input.
    (:equal (nth 1 (vowls-tests--complete
                    (list (list :incomplete t :completion (vector (vowls-tests--item "fred"))))
                    "fr"))
            '(2))))

(cort-deftest vowls/fuzzy
  '((:eq (> (vowls--fuzzy-score "fo" "foo") (vowls--fuzzy-score "fo" "afoo")) t)
    (:eq (> (vowls--fuzzy-score "fb" "foo_bar") (vowls--fuzzy-score "fb" "fxxxxb")) t)
    (:eq (vowls--fuzzy-score "zz" "foo") nil)
    (:eq (= (vowls--fuzzy-score "Ar" "Arc") (vowls--fuzzy-score "Ar" "ArcSwap")) t)
    (:eq (> (vowls--fuzzy-score "Arc" "Arc") (vowls--fuzzy-score "Arc" "ArcSwap")) t)
    (:eq (and (vowls-cancelled-p '(vowls-server-error -32802 "x")) t) t)))

(defun vowls-tests--map (beg end changes)
  "Map BEG and END over CHANGES, a list of (BEG OLD NEW) from version 0."
  (with-temp-buffer
    (let ((v 0))
      (setq vowls--version (length changes)
            vowls--change-log (reverse (mapcar (lambda (c) (cons (cl-incf v) c)) changes)))
      (vowls-map-region beg end 0))))

(defun vowls-tests--propertize ()
  "Return whether the syntax properties reach the end of a long buffer later.
An edit at its start makes them stale.  Point must not move meanwhile."
  (with-temp-buffer
    (insert (make-string 100000 ?x))
    (let ((parse-sexp-lookup-properties t)
          (syntax-propertize-function (lambda (_beg _end))))
      (syntax-propertize (point-max))
      (goto-char (point-min))
      (insert "y")
      (goto-char 50)
      (vowls--propertize-ahead (point-min) (point-max))
      (vowls-tests--wait-until
       (lambda () (and (>= syntax-propertize--done (point-max)) (null vowls--propertize-timer))) 5)
      (and (>= syntax-propertize--done (point-max)) (= (point) 50)))))

(cort-deftest vowls/propertize
  '((:eq (vowls-tests--propertize) t)))

(cort-deftest vowls/map-region
  '((:equal (vowls-tests--map 10 20 '((30 0 5))) '(10 . 20))
    (:equal (vowls-tests--map 10 20 '((1 0 5))) '(15 . 25))
    (:equal (vowls-tests--map 10 20 '((20 0 3))) '(10 . 20))
    (:equal (vowls-tests--map 10 20 '((15 2 0))) nil)
    (:equal (vowls-tests--map 10 20 '((1 3 0) (30 0 1))) '(7 . 17))))

(defun vowls-tests--edit (start end text)
  "Return a text edit replacing START to END, both (LINE . CHARACTER), with TEXT."
  (list :range (list :start (list :line (car start) :character (cdr start))
                     :end (list :line (car end) :character (cdr end)))
        :newText text))

(defun vowls-tests--format (typed)
  "Format a buffer slowly while TYPED is typed at its end; return the text."
  (vowls-tests--with-buffer
      (list (vowls-tests--contact
             :delays '(:textDocument/formatting 0.3)
             :formatting (vector (vowls-tests--edit '(0 . 2) '(0 . 4) " "))))
      "fn  x()\nlast\n"
    (vowls-format-buffer)
    (goto-char (point-max))
    (insert typed)
    (vowls-tests--wait-until (lambda () (string-prefix-p "fn x" (buffer-string))) 3)
    (buffer-string)))

(defun vowls-tests--format-conflict ()
  "Edit inside the region being formatted; return the text right after the answer."
  (vowls-tests--with-buffer
      (list (vowls-tests--contact
             :hold ["textDocument/formatting"]
             :formatting (vector (vowls-tests--edit '(0 . 2) '(0 . 4) " "))))
      "fn  x()\n"
    (let ((server (car vowls--servers)))
      (vowls-format-buffer)
      (vowls-tests--wait-until
       (lambda () (seq-contains-p (plist-get (vowls-tests--log server) :methods)
                                  "textDocument/formatting")))
      (goto-char 4)
      (insert "Z")
      (vowls-tests--release server "textDocument/formatting")
      (vowls-tests--wait-until (lambda () vowls--format-retry-timer) 3)
      (buffer-string))))

(defun vowls-tests--format-content-modified ()
  "Format with a server that drops the first request; return the text."
  (vowls-tests--with-buffer
      (list (vowls-tests--contact
             :content_modified ["textDocument/formatting"]
             :formatting (vector (vowls-tests--edit '(0 . 2) '(0 . 4) " "))))
      "fn  x()\n"
    (vowls-format-buffer)
    (vowls-tests--wait-until (lambda () vowls--format-retry-timer) 3)
    ;; Batch Emacs runs no idle timers; run the retry as idleness would.
    (when vowls--format-retry-timer
      (timer-event-handler vowls--format-retry-timer))
    (vowls-tests--wait-until (lambda () (string-prefix-p "fn x" (buffer-string))) 3)
    (buffer-string)))

(cort-deftest vowls/format
  '((:equal (vowls-tests--format "typed\n") "fn x()\nlast\ntyped\n")
    (:equal (vowls-tests--format-content-modified) "fn x()\n")
    (:equal (vowls-tests--format-conflict) "fn Z x()\n")))

(defun vowls-tests--location (line)
  "Return a location of LINE in the test file."
  (list :uri (vowls-path-to-uri (expand-file-name "test.txt" default-directory))
        :range (list :start (list :line line :character 0) :end (list :line line :character 1))))

(defun vowls-tests--references ()
  "List references from two servers, one failing once with ContentModified.
Return the number of references and whether the source window stayed selected."
  (let ((count nil) (selected nil))
    (vowls-tests--with-buffer
        (list (vowls-tests--contact :name "a" :delays '(:textDocument/references 0.2)
                                    :content_modified ["textDocument/references"]
                                    :references (vector (vowls-tests--location 0)
                                                        (vowls-tests--location 1)))
              (vowls-tests--contact :name "b"
                                    :references (vector (vowls-tests--location 1)
                                                        (vowls-tests--location 2))))
        "a\nb\nc\n"
      (switch-to-buffer (current-buffer))
      (let ((vowls-references-functions
             (list (lambda (xrefs _done) (setq count (length xrefs))))))
        (vowls-find-references)
        (setq selected (eq (window-buffer (selected-window)) (current-buffer)))
        (vowls-tests--wait-until (lambda () count) 5)))
    (list count selected)))

(defun vowls-tests--partial-references ()
  "Return the number of references a server sends as partial results."
  (let ((count nil))
    (vowls-tests--with-buffer
        (list (vowls-tests--contact :partial t
                                    :references (vector (vowls-tests--location 0)
                                                        (vowls-tests--location 2))))
        "a\nb\nc\n"
      (let ((vowls-references-functions
             (list (lambda (xrefs done) (when done (setq count (length xrefs)))))))
        (vowls-find-references)
        (vowls-tests--wait-until (lambda () count) 5)))
    count))

(cort-deftest vowls/references
  '((:equal (vowls-tests--references) '(3 t))
    (:eql (vowls-tests--partial-references) 2)))

(defun vowls-tests--diagnostics ()
  "Return the number of diagnostics of each of two servers."
  (vowls-tests--with-buffer
      (list (vowls-tests--contact :name "a" :diagnostics
                                  (vector (list :range (vowls-tests--range 0) :message "a1" :severity 1)))
            (vowls-tests--contact :name "b" :diagnostics
                                  (vector (list :range (vowls-tests--range 0) :message "b1" :severity 2)
                                          (list :range (vowls-tests--range 1) :message "b2" :severity 2))))
      "x\ny\n"
    (vowls-tests--wait-until (lambda () (= (length vowls--diagnostics) 2)))
    (mapcar (lambda (s) (length (alist-get s vowls--diagnostics))) vowls--servers)))

(defun vowls-tests--untrusted-diagnostics ()
  "Return the number of diagnostics Flymake shows in an untrusted file."
  (let ((trusted-content nil))
    (vowls-tests--with-buffer
        (list (vowls-tests--contact :diagnostics
                                    (vector (list :range (vowls-tests--range 0)
                                                  :message "a" :severity 1))))
        "x\ny\n"
      (vowls-tests--wait-until (lambda () vowls--diagnostics))
      (flymake-start)
      (vowls-tests--wait-until #'flymake-diagnostics)
      (length (flymake-diagnostics)))))

(defun vowls-tests--inline-diagnostics-teardown ()
  "Return whether the inline diagnostic disappears when vowls is disabled."
  (vowls-tests--with-buffer
      (list (vowls-tests--contact :diagnostics
                                 (vector (list :range (vowls-tests--range 0)
                                               :message "inline diagnostic" :severity 1))))
      "x\ny\n"
    (set (make-local-variable
          (if (boundp 'flymake-inline-diagnostics)
              'flymake-inline-diagnostics
            'flymake-show-diagnostics-at-end-of-line))
         'eol)
    (vowls-tests--wait-until (lambda () vowls--diagnostics))
    (flymake-start)
    (cl-flet ((inline-overlay ()
                (cl-find-if (lambda (overlay) (overlay-get overlay 'flymake--eol-overlay))
                            (overlays-in (point-min) (point-max)))))
      (cl-assert (vowls-tests--wait-until #'inline-overlay))
      (vowls-mode -1)
      (and (null (flymake-diagnostics)) (not (inline-overlay))))))

(defun vowls-tests--range (line &optional start end)
  "Return the range in LINE between START and END, defaulting to 0 and 1."
  (list :start (list :line line :character (or start 0))
        :end (list :line line :character (or end 1))))

(defun vowls-tests--pull-diagnostics ()
  "Return what Flymake shows from a pushing and a pulled server.
Flymake starts once, before the servers are ready.  Return its
messages, the number of pulls before and after the server asks to
refresh, and whether vowls declares that it supports refreshing."
  (let ((vowls-tests--wait-for-open nil))
    (vowls-tests--with-buffer
        (list (vowls-tests--contact :name "push" :diagnostics
                                    (vector (list :range (vowls-tests--range 0)
                                                  :message "pushed" :severity 2)))
              (vowls-tests--contact :name "pull" :delays '(:initialize 0.2)
                                    :pull_diagnostics
                                    (vector (list :range (vowls-tests--range 1)
                                                  :message "pulled" :severity 1))))
        "x\ny\n"
      (cl-assert (cl-notany #'vowls-server-ready-p vowls--servers))
      (flymake-start)
      (vowls-tests--wait-until (lambda () (= (length (flymake-diagnostics)) 2)))
      (let ((server (cadr vowls--servers)))
        (cl-flet ((pulls ()
                    (cl-count "textDocument/diagnostic"
                              (plist-get (vowls-tests--log server) :methods) :test #'equal)))
          (let ((texts (sort (mapcar (lambda (diag) (flymake-diagnostic-text diag '(message)))
                                     (flymake-diagnostics))
                             #'string<))
                (before (pulls))
                (params (vowls-tests--wait (vowls-request server 'fake/initialize nil))))
            (vowls-tests--wait
             (vowls-request server 'fake/request
                            '(:id "refresh" :method "workspace/diagnostic/refresh")))
            (vowls-tests--wait-until (lambda () (> (pulls) before)))
            (vowls-tests--wait-until (lambda () (= (length (flymake-diagnostics)) 2)))
            (list texts before (pulls)
                  (plist-get (plist-get (plist-get (plist-get params :capabilities) :workspace)
                                        :diagnostics)
                             :refreshSupport))))))))

(cort-deftest vowls/diagnostics
  '((:equal (vowls-tests--diagnostics) '(1 2))
    (:equal (vowls-tests--pull-diagnostics) '(("pulled" "pushed") 1 2 t))
    (:eql (vowls-tests--untrusted-diagnostics) 1)
    (:eq (vowls-tests--inline-diagnostics-teardown) t)))

(cort-deftest vowls/lookup
  '((:equal (let ((vowls-server-programs '(((foo-mode bar-mode) . ("x" "y")))))
              (vowls--lookup 'bar-mode nil))
            '("bar" ("x" "y")))
    (:equal (let ((vowls-server-programs '((python-ts-mode . (("ruff" "server") ("ty" "server"))))))
              (vowls--lookup 'python-ts-mode nil))
            '("python" ("ruff" "server") ("ty" "server")))
    (:equal (let ((vowls-server-programs '(((foo-mode :language-id "foolang") . ("x")))))
              (vowls--lookup 'foo-mode nil))
            '("foolang" ("x")))))

(defun vowls-tests--client-capabilities ()
  "Return the contact overrides and selected fields received by the server."
  (vowls-tests--with-buffer
      (append (vowls-tests--contact)
              '(:initializationOptions (:hasWidgets t)
                :clientCapabilities (:lean (:rpcWireFormat "v1")
                                     :textDocument (:hover (:contentFormat ["plaintext"])))))
      ""
    (let* ((server (car (vowls-buffer-servers)))
           (params (vowls-tests--wait (vowls-request server 'fake/initialize nil)))
           (caps (plist-get params :capabilities))
           (hover (plist-get (plist-get caps :textDocument) :hover)))
      (list (vowls-server-client-capabilities server)
            (plist-get params :initializationOptions)
            (plist-get caps :lean)
            (plist-get hover :contentFormat)
            (plist-get hover :dynamicRegistration)
            (plist-get (plist-get caps :workspace) :applyEdit)))))

(cort-deftest vowls/client-capabilities
  '((:equal (let* ((defaults '(:a (:b (:c t :d [1 2]))))
                   (overrides '(:a (:b (:d [3] :e t)) :f t))
                   (merged (vowls--merge-capabilities defaults overrides))
                   (nested (plist-get (plist-get merged :a) :b)))
              (list (plist-get merged :f) (plist-get nested :c)
                    (plist-get nested :d) (plist-get nested :e)
                    defaults overrides))
            '(t t [3] t
              (:a (:b (:c t :d [1 2])))
              (:a (:b (:d [3] :e t)) :f t)))
    (:equal (vowls-tests--client-capabilities)
            '((:lean (:rpcWireFormat "v1") :textDocument (:hover (:contentFormat ["plaintext"])))
              (:hasWidgets t) (:rpcWireFormat "v1") ["plaintext"] :json-false t))))

(cort-deftest vowls/buffer-servers
  '((:equal (with-temp-buffer (vowls-buffer-servers)) nil)
    (:equal (let ((vowls--servers (list 'first 'second)))
              (let ((servers (vowls-buffer-servers)))
                (setcar servers 'changed)
                (list servers (vowls-buffer-servers))))
            '((changed second) (first second)))))

;;; Commands and features

(defun vowls-tests--rename ()
  "Rename the first word; return the text."
  (vowls-tests--with-buffer (list (vowls-tests--contact)) "fred x\n"
    (vowls-rename "barney")
    (vowls-tests--wait-until (lambda () (string-prefix-p "barney" (buffer-string))) 5)
    (buffer-string)))

(defun vowls-tests--code-action (title)
  "Run the code action whose title starts with TITLE; return the text."
  (vowls-tests--with-buffer (list (vowls-tests--contact)) "fred x\n"
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt choices &rest _)
                 (car (cl-find-if (lambda (c) (string-prefix-p title (car c))) choices)))))
      (vowls-code-actions (point) (point))
      (vowls-tests--wait-until (lambda () (not (string-prefix-p "fred" (buffer-string)))) 5))
    (buffer-string)))

(defun vowls-tests--symbols ()
  "Return the workspace symbols for `fr' and the imenu index."
  (vowls-tests--with-buffer (list (vowls-tests--contact)) "x\nfred\n"
    (list (length (xref-backend-apropos 'vowls "fr"))
          (mapcar #'car (vowls-imenu-create-index)))))

(defconst vowls-tests--highlights
  [(:range (:start (:line 0 :character 2) :end (:line 0 :character 3)) :kind 3)
   (:range (:start (:line 0 :character 4) :end (:line 0 :character 5)) :kind 2)]
  "Document highlight ranges for a UTF-16 test document.")

(defun vowls-tests--document-highlights ()
  "Return the highlight ranges, faces, routing and cleanup after point moves."
  (vowls-tests--with-buffer
      (list (vowls-tests--contact :encoding "utf-8" :document_highlights [])
            (append (vowls-tests--contact :encoding "utf-16" :document_highlights
                                          vowls-tests--highlights
                                          :hold ["textDocument/documentHighlight"])
                    '(:vowls-priority 1)))
      "😀x x\n"
    (let* ((primary (car vowls--servers))
           (secondary (cadr vowls--servers))
           (request (vowls-highlight-symbol))
           (pending (vow-state request)))
      (vowls-tests--release primary "textDocument/documentHighlight")
      (vowls-tests--wait request)
      (let ((highlights (mapcar (lambda (overlay)
                                  (list (overlay-start overlay) (overlay-end overlay)
                                        (overlay-get overlay 'face)))
                                (reverse vowls--symbol-highlight-overlays)))
            (other (plist-get (vowls-tests--log secondary) :methods)))
        (forward-char)
        (vowls--clear-symbol-highlights-on-move)
        (list pending highlights
              (seq-contains-p other "textDocument/documentHighlight")
              vowls--symbol-highlight-overlays)))))

(defun vowls-tests--cancel-document-highlights (action)
  "Return whether ACTION cancels pending highlights without painting them."
  (vowls-tests--with-buffer
      (list (vowls-tests--contact :document_highlights vowls-tests--highlights
                                 :hold ["textDocument/documentHighlight"]))
      "😀x x\n"
    (let* ((server (car vowls--servers))
           (request (vowls-highlight-symbol))
           (token (nth 2 vowls--symbol-highlight)))
      (pcase action
        ('edit (insert "prefix "))
        ('rename (set-visited-file-name (expand-file-name "renamed.txt" dir) t)))
      (vowls-tests--release server "textDocument/documentHighlight")
      (vowls-tests--wait request)
      (list (vowls-token-cancelled token) vowls--symbol-highlight
            vowls--symbol-highlight-overlays))))

(cort-deftest vowls/document-highlights
  '((:equal (vowls-tests--document-highlights)
            '(pending ((2 3 vowls-document-highlight-write) (4 5 vowls-document-highlight))
                      nil nil))
    (:equal (vowls-tests--cancel-document-highlights 'edit) '(t nil nil))
    (:equal (vowls-tests--cancel-document-highlights 'rename) '(t nil nil))
    (:eq (lookup-key vowls-mode-map (kbd "C-c C-l h")) #'vowls-highlight-symbol)))

(defun vowls-tests--eldoc ()
  "Return the hover and the signature eldoc shows at point."
  (vowls-tests--with-buffer (list (vowls-tests--contact)) "f(a, b)\n"
    (let (hover signature)
      (vowls-eldoc-hover (lambda (s &rest _) (setq hover s)))
      (vowls-eldoc-signature (lambda (s &rest _) (setq signature s)))
      (vowls-tests--wait-until (lambda () (and hover signature)) 5)
      (list hover (substring-no-properties signature)
            (and (memq 'eldoc-highlight-function-argument
                       (ensure-list (get-text-property 5 'face signature)))
                 t)))))

(defun vowls-tests--format-on-save (late)
  "Save with `vowls-format-on-save'; when LATE, edit after formatting starts.
Return the saved file and whether the buffer is unmodified."
  (vowls-tests--with-buffer
      (list (vowls-tests--contact :formatting (vector (vowls-tests--edit '(0 . 2) '(0 . 4) " "))))
      "fn  x()\n"
    (setq-local vowls-format-on-save t)
    (vowls--prepare-save-format)
    (vowls-tests--wait-until (lambda () vowls--save-format) 5)
    (goto-char (point-max))
    (insert (if late "y\n" ""))
    (set-buffer-modified-p t)
    (save-buffer)
    (let ((saved (lambda () (with-temp-buffer (insert-file-contents file) (buffer-string)))))
      (vowls-tests--wait-until (lambda () (string-prefix-p "fn x" (funcall saved))) 5)
      (list (funcall saved) (not (buffer-modified-p))))))

(defun vowls-tests--slow-definition ()
  "Ask for a definition slower than `vowls-xref-wait'.
Return the error message and how many results were shown later."
  (let ((shown nil) (message nil))
    (vowls-tests--with-buffer
        (list (vowls-tests--contact :delays '(:textDocument/definition 0.8)
                                    :references (vector (vowls-tests--location 0))))
        "fred\n"
      (cl-letf (((symbol-function 'xref-show-xrefs)
                 (lambda (fetcher _display) (setq shown (length (funcall fetcher))))))
        (let ((vowls-xref-wait 0.2))
          (condition-case err
              (xref-backend-definitions 'vowls (xref-backend-identifier-at-point 'vowls))
            (user-error (setq message (error-message-string err)))))
        (vowls-tests--wait-until (lambda () shown) 5)))
    (list (and message (string-match-p "Still searching" message) t) shown)))

(defun vowls-tests--file-watch ()
  "Return whether the server's file watcher is registered and reports a new file."
  (vowls-tests--with-buffer (list (vowls-tests--contact :watch t)) "x\n"
    (let ((server (car vowls--servers)))
      (vowls-tests--wait-until (lambda () (gethash (cons server "watch") vowls--file-watches)) 5)
      (list (and (gethash (cons server "watch") vowls--file-watches) t)
            (progn
              (vowls--file-changed server (list nil 'created (expand-file-name "new.txt" default-directory))
                                   (list (list default-directory (vowls--glob-regexp "**/*.txt") 7)))
              (and (seq-contains-p (plist-get (vowls-tests--log server) :methods)
                                   "workspace/didChangeWatchedFiles")
                   t))))))

(cort-deftest vowls/commands
  '((:equal (vowls-tests--rename) "barney x\n")
    (:equal (vowls-tests--code-action "Shout") "SHOUT x\n")
    ;; The server answers the command with workspace/applyEdit.
    (:equal (vowls-tests--code-action "Apply by command") "applied x\n")
    (:equal (vowls-tests--symbols) '(1 ("fred")))
    (:equal (vowls-tests--eldoc) '("fake hover" "f(a, b)" t))
    (:equal (vowls-tests--format-on-save nil) '("fn x()\n" t))
    (:equal (vowls-tests--format-on-save t) '("fn x()\ny\n" t))
    (:equal (vowls-tests--slow-definition) '(t 1))
    (:equal (vowls-tests--file-watch) '(t t))
    (:eq (and (string-match-p (vowls--glob-regexp "**/*.{rs,toml}") "/a/b/Cargo.toml") t) t)))

(defun vowls-tests--dropped-hints ()
  "Ask for hints with a server that drops the first request.
Return the number of hints painted after the request is sent again."
  (let ((again nil))
    (vowls-tests--with-buffer
        (list (vowls-tests--contact :content_modified ["textDocument/inlayHint"])) "ab\n"
      (setq-local vowls-inlay-hints t)
      (switch-to-buffer (current-buffer))
      ;; Forget the request scheduled when the document opened.
      (when vowls--display-timer (cancel-timer vowls--display-timer))
      (setq vowls--display-timer nil)
      (vowls--inlay-request)
      ;; Batch Emacs runs no idle timers; run the new request as idleness would.
      (setq again (vowls-tests--wait-until (lambda () vowls--display-timer) 3))
      (when again (timer-event-handler vowls--display-timer))
      (vowls-tests--wait-until
       (lambda () (seq-find (lambda (o) (overlay-get o 'vowls-inlay-hint)) (overlays-in 1 (point-max)))) 3)
      (length (seq-filter (lambda (o) (overlay-get o 'vowls-inlay-hint)) (overlays-in 1 (point-max)))))))

(defun vowls-tests--dropped-display-limit ()
  "Return the requests sent to a server that drops all token and hint requests.
The value is a list of the number of token requests, the number of hint
requests and the delays of the retries.  Then the buffer is scheduled
again, and the last element is the number of retries left to use."
  (let ((delays nil))
    (vowls-tests--with-buffer
        (list (vowls-tests--contact
               :semantic_tokens [0 0 1 0 0]
               :always_server_cancelled ["textDocument/semanticTokens/full"
                                         "textDocument/inlayHint"]))
        "ab\n"
      (setq-local vowls-semantic-tokens t vowls-inlay-hints t)
      (switch-to-buffer (current-buffer))
      (when vowls--display-timer (cancel-timer vowls--display-timer))
      (vowls--display-request (current-buffer))
      (cl-letf* ((idle (lambda () (not (or vowls--semantic-pending vowls--inlay-tokens))))
                 (run (symbol-function 'run-at-time))
                 ((symbol-function 'run-at-time)
                  (lambda (time repeat function &rest args)
                    (when (eq function #'vowls--display-request) (push time delays))
                    (apply run time repeat function args))))
        (vowls-tests--wait-until idle)
        (while (and vowls--display-timer (< (length delays) 9))
          (timer-event-handler vowls--display-timer)
          (vowls-tests--wait-until idle))
        (let ((methods (plist-get (vowls-tests--log (car vowls--servers)) :methods)))
          (vowls--schedule-display)
          (list (cl-count "textDocument/semanticTokens/full" methods :test #'equal)
                (cl-count "textDocument/inlayHint" methods :test #'equal)
                (nreverse delays)
                (- vowls--display-max-retries vowls--display-retries)))))))

(cort-deftest vowls/hints
  '((:eql (vowls-tests--dropped-hints) 1)
    (:equal (vowls-tests--dropped-display-limit) '(4 4 (0.5 1.0 2.0) 3))))

(defun vowls-tests--release (server method)
  "Release the requests for METHOD held by the fake SERVER."
  (jsonrpc-notify server 'fake/release (list :method method)))

(defun vowls-tests--late-disk-save (failure)
  "Return the disk text, buffer text and format requests after a save.
When FAILURE is non-nil, make the underlying write fail."
  (vowls-tests--with-buffer
      (list (vowls-tests--contact :hold ["textDocument/formatting"]
                                  :formatting (vector (vowls-tests--edit '(0 . 0) '(0 . 1) "A"))))
      "a"
    (let ((server (car vowls--servers))
          (require-final-newline nil))
      (setq-local vowls-format-on-save t)
      (goto-char (point-max))
      (insert "bc")
      (if failure
          (let ((write-contents-functions (list (lambda () (error "Write failed")))))
            (condition-case nil (save-buffer) (error nil)))
        (save-buffer))
      (insert " UNSAVED")
      (vowls-tests--wait (vow-delay 0))
      (vowls-tests--release server "textDocument/formatting")
      (unless failure
        (cl-assert (vowls-tests--wait-until (lambda () (string-prefix-p "Abc" (buffer-string))))))
      (list (with-temp-buffer (insert-file-contents file) (buffer-string))
            (buffer-string) (buffer-modified-p)
            (cl-count "textDocument/formatting" (plist-get (vowls-tests--log server) :methods)
                      :test #'equal)))))

(cort-deftest vowls/late-disk-save
  '((:equal (vowls-tests--late-disk-save nil) '("abc" "Abc UNSAVED" t 1))
    (:equal (vowls-tests--late-disk-save t) '("a" "abc UNSAVED" t 0))))

(defun vowls-tests--document-edit (file version)
  "Return a TextDocumentEdit for FILE at VERSION."
  (list :textDocument (list :uri (vowls-path-to-uri file) :version version)
        :edits (vector (vowls-tests--edit '(0 . 0) '(0 . 1) "X"))))

(defun vowls-tests--workspace-edit (case)
  "Return the result, texts and commands for the workspace edit CASE."
  (vowls-tests--with-buffer (list (vowls-tests--contact)) "abc"
    (let* ((server (car vowls--servers))
           (other (expand-file-name "other.txt" dir))
           (source (current-buffer))
           (other-buffer (progn (with-temp-file other (insert "def"))
                                (find-file-noselect other)))
           (first (vowls-tests--document-edit file vowls--version)))
      (unwind-protect
          (let* ((versions (when (eq case 'conflict)
                             (with-current-buffer other-buffer (vowls-ensure))
                             (vowls--workspace-versions)))
                 (second (pcase case
                           ('unsupported '(:kind "delete" :uri "file:///unsupported"))
                           ('conflict (vowls-tests--document-edit other nil))
                           ('stale (vowls-tests--document-edit other -1))
                           ('overlap (list :textDocument (list :uri (vowls-path-to-uri other))
                                           :edits (vector (vowls-tests--edit '(0 . 0) '(0 . 2) "X")
                                                          (vowls-tests--edit '(0 . 1) '(0 . 3) "Y"))))
                           (_ (vowls-tests--document-edit other 0))))
                 (edit (list :documentChanges (vector first second))))
            (when versions
              (with-current-buffer other-buffer
                (goto-char (point-min))
                (delete-char 1)
                (insert "D")))
            (let ((result (if versions
                              (vowls-apply-workspace-edit edit server versions)
                            (vowls--handle-apply-edit server (list :edit edit)))))
              (when (eq case 'stale)
                (vowls-tests--wait
                 (vowls--run-code-action server (list :edit edit :command "fake.apply") nil)))
              (list (if (consp result)
                        (append (list :applied (plist-get result :applied))
                                (when (plist-member result :failureReason)
                                  (list :hasReason (and (stringp (plist-get result :failureReason))
                                                        (> (length (plist-get result :failureReason)) 0)))))
                      result)
                    (with-current-buffer source (buffer-string))
                    (with-current-buffer other-buffer (buffer-string))
                    (cl-count "workspace/executeCommand" (plist-get (vowls-tests--log server) :methods)
                              :test #'equal))))
        (with-current-buffer other-buffer (set-buffer-modified-p nil))
        (kill-buffer other-buffer)))))

(cort-deftest vowls/workspace-edit
  '((:equal (vowls-tests--workspace-edit 'matching) '((:applied t) "Xbc" "Xef" 0))
    (:equal (vowls-tests--workspace-edit 'stale) '((:applied :json-false :hasReason t) "abc" "def" 0))
    (:equal (vowls-tests--workspace-edit 'unsupported) '((:applied :json-false :hasReason t) "abc" "def" 0))
    (:equal (vowls-tests--workspace-edit 'overlap) '((:applied :json-false :hasReason t) "abc" "def" 0))
    (:equal (vowls-tests--workspace-edit 'conflict) '(nil "abc" "Def" 0))))

(defun vowls-tests--staggered-open ()
  "Return both servers' text, change counts and sent versions at two sync points."
  (let ((vowls-tests--wait-for-open nil))
    (vowls-tests--with-buffer
        (list (vowls-tests--contact :name "early")
              (vowls-tests--contact :name "late" :hold ["initialize"]))
        "a"
      (pcase-let ((`(,early ,late) vowls--servers))
        (cl-assert (vowls-tests--wait-until (lambda () (memq early vowls--opened))))
        (cl-assert (eq (vowls-server-status late) 'starting))
        (goto-char (point-max))
        (insert "b")
        (vowls-tests--release late "initialize")
        (cl-assert (vowls-tests--wait-until (lambda () (memq late vowls--opened))))
        (let ((texts (mapcar #'vowls-tests--server-text vowls--servers))
              (counts (mapcar (lambda (s)
                                (cl-count "textDocument/didChange" (plist-get (vowls-tests--log s) :methods)
                                          :test #'equal))
                              vowls--servers)))
          (insert "c")
          (list texts counts (mapcar #'vowls-tests--server-text vowls--servers)
                (mapcar #'cdr vowls--server-versions)))))))

(defun vowls-tests--language-id ()
  "Return the language ids of two buffers sharing one server."
  (vowls-tests--with-buffer (list (vowls-tests--contact)) "x"
    (let ((server (car vowls--servers))
          (vowls-server-programs
           (list (cons '(text-mode :language-id "typescriptreact") (list (vowls-tests--contact)))))
          (tsx (expand-file-name "b.tsx" dir)))
      (with-temp-file tsx (insert "y"))
      (let ((tsx-buffer (find-file-noselect tsx)))
        (unwind-protect
            (with-current-buffer tsx-buffer
              (text-mode)
              (vowls-ensure)
              (list (eq server (car vowls--servers))
                    (mapcar (lambda (doc) (plist-get doc :languageId))
                            (plist-get (vowls-tests--log server) :opened))))
          (kill-buffer tsx-buffer))))))

(defun vowls-tests--revert (starting)
  "Return the identity and status of the server after reverting.
When STARTING is non-nil, revert before didOpen."
  (let ((vowls-tests--wait-for-open (not starting)))
    (vowls-tests--with-buffer
        (list (if starting (vowls-tests--contact :hold ["initialize"]) (vowls-tests--contact)))
        "abc"
      (let ((server (car vowls--servers))
            (text-mode-hook '(vowls-ensure))
            (timer-ran nil))
        (revert-buffer t t)
        (run-at-time 0 nil (lambda () (setq timer-ran t)))
        (cl-assert (vowls-tests--wait-until (lambda () timer-ran)))
        (let ((status (vowls-server-status server)))
          (when starting
            (vowls-tests--release server "initialize")
            (cl-assert (vowls-tests--wait-until (lambda () (memq server vowls--opened)))))
          (list (eq server (car vowls--servers)) status (vowls-server-status server)))))))

(cort-deftest vowls/open
  '((:equal (vowls-tests--staggered-open) '(("ab" "ab") (1 0) ("abc" "abc") (2 2)))
    (:equal (vowls-tests--language-id) '(t ("text" "typescriptreact")))
    (:equal (vowls-tests--revert nil) '(t ready ready))
    (:equal (vowls-tests--revert t) '(t starting ready))))

(defun vowls-tests--other-buffer ()
  "Return the request's server identity and workspace candidates in another buffer."
  (vowls-tests--with-buffer (list (vowls-tests--contact)) "a\nfred\n"
    (let ((server (car vowls--servers))
          (all (vowls--request-all :hover :textDocument/hover #'vowls-position-params))
          (table (vowls--workspace-symbol-table (current-buffer)))
          (vowls--workspace-symbol-state nil))
      (with-temp-buffer
        (funcall table "fr" nil t)
        (list (eq server (caar (vowls-tests--wait all)))
              (mapcar #'substring-no-properties
                      (vowls-tests--wait-until (lambda () (funcall table "fr" nil t)) 1)))))))

;; VOWLS-02
(defun vowls-tests--workspace-symbol-choice (nth)
  "Return candidates and xref line after choosing the NTH workspace symbol."
  (vowls-tests--with-buffer
      (list (vowls-tests--contact :workspace_symbols [(:name "new" :containerName "A" :line 0)
                                                      (:name "new" :containerName "B" :line 1)]))
      "new\nnew\n"
    (let (candidates xrefs)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt table &rest _)
                   (setq candidates
                         (mapcar #'substring-no-properties
                                 (vowls-tests--wait-until (lambda () (funcall table "new" nil t)) 1)))
                   (nth nth candidates)))
                ((symbol-function 'xref-show-xrefs)
                 (lambda (fetcher _) (setq xrefs (funcall fetcher)))))
        (vowls-workspace-symbol)
        (vowls-tests--wait-until (lambda () xrefs) 1)
        (list candidates
              (mapcar (lambda (xref) (xref-location-line (xref-item-location xref))) xrefs))))))

(cort-deftest vowls/workspace-symbol
  '((:equal (vowls-tests--workspace-symbol-choice 1)
            '(("new  A  test.txt:1" "new  B  test.txt:2") (2)))
    (:equal (vowls-tests--workspace-symbol-choice 0)
            '(("new  A  test.txt:1" "new  B  test.txt:2") (1)))))

;; VOWLS-01
(defun vowls-tests--set-visited-file-name ()
  "Return document notifications around a change of a buffer's visited file."
  (vowls-tests--with-buffer (list (vowls-tests--contact)) "a\n"
    (let* ((server (car vowls--servers))
           (old (plist-get (vowls-text-document) :uri)))
      (goto-char (point-max))
      (insert "b")
      (set-visited-file-name (expand-file-name "b.txt" dir))
      (insert "c")
      (vowls-send-changes)
      (let ((new (plist-get (vowls-text-document) :uri)))
        (list (and (memq server vowls--opened) t)
              (mapcar (pcase-lambda (`[,method ,uri])
                        (list method (cond ((equal uri old) 'old) ((equal uri new) 'new) (t uri))))
                      (plist-get (vowls-tests--log server) :documents))
              (vowls-tests--wait (vowls-request server 'fake/text (list :uri old)))
              (vowls-tests--server-text server))))))

(cort-deftest vowls/set-visited-file-name
  '((:equal (vowls-tests--set-visited-file-name)
            '(t (("textDocument/didOpen" old) ("textDocument/didChange" old)
                   ("textDocument/didClose" old) ("textDocument/didOpen" new)
                   ("textDocument/didChange" new))
              nil "a\nbc"))))

(defun vowls-tests--retry-after-kill ()
  "Return the answers and request count when a retry loses its source buffer."
  (vowls-tests--with-buffer
      (list (vowls-tests--contact :hold ["textDocument/hover"]
                                  :content_modified ["textDocument/hover"])) "a"
    (let* ((server (car vowls--servers))
           (query (with-temp-buffer
                    (setq-local vowls--servers (list server))
                    (vowls--request-all :hover :textDocument/hover #'vowls-position-params))))
      (vowls-tests--release server "textDocument/hover")
      (list (vowls-tests--wait query)
            (cl-count "textDocument/hover" (plist-get (vowls-tests--log server) :methods)
                      :test #'equal)))))

(cort-deftest vowls/request-origin
  '((:equal (vowls-tests--other-buffer) '(t ("fred  test.txt:2")))
    (:equal (vowls-tests--retry-after-kill) '(nil 1))))

(defun vowls-tests--startup-failure (exit)
  "Return the result of queued and later requests after an initialize failure.
When EXIT is non-nil, kill the process before it answers."
  (let ((vowls-tests--wait-for-open nil))
    (vowls-tests--with-buffer
        (list (vowls-tests--contact :hold ["initialize"] :initialize_error t)
              (vowls-tests--contact :name "working")) "a"
      (let ((bad (car vowls--servers))
            (good (cadr vowls--servers)))
        (vowls-server-when-ready bad (lambda () (error "Test queue callback")))
        (let ((request (vow-all-settled (list (vowls-request bad 'fake/log nil))))
              (all (vowls--request-all :hover :textDocument/hover #'vowls-position-params)))
          (if exit (delete-process (vowls--server-process bad))
            (vowls-tests--release bad "initialize"))
          (list (car (plist-get (car (vowls-tests--wait request)) :reason))
                (eq good (caar (vowls-tests--wait all)))
                (vowls-server-status bad)
                (jsonrpc-running-p bad)
                (length (vowls-server--queue bad))
                (memq bad (vowls-servers))
                (condition-case err
                    (vowls-tests--wait (vowls-request bad 'fake/log nil) 1)
                  (vowls-server-exited (car err)))))))))

(defun vowls-tests--startup-timeout ()
  "Return timeout and cancellation reasons for queued requests.
Also return the server status and the number of requests left queued."
  (let ((vowls-tests--wait-for-open nil))
    (vowls-tests--with-buffer (list (vowls-tests--contact :hold ["initialize"])) "a"
      (let* ((server (car vowls--servers))
             (queued (length (vowls-server--queue server)))
             (token (vowls-token-create))
             (results (vow-all-settled (list (vowls-request server 'fake/log nil :timeout 0.02)
                                            (vowls-request server 'fake/log nil :token token)))))
        (vowls-token-cancel token)
        (list (mapcar (lambda (result) (car (plist-get result :reason)))
                      (vowls-tests--wait results 1))
              (vowls-server-status server)
              (- (length (vowls-server--queue server)) queued))))))

(defun vowls-tests--shutdown-during-startup ()
  "Return rejection reasons for requests before and during shutdown."
  (let ((vowls-tests--wait-for-open nil))
    (vowls-tests--with-buffer (list (vowls-tests--contact :hold ["initialize" "shutdown"])) "a"
      (let* ((server (car vowls--servers))
             (first (vowls-request server 'fake/log nil)))
        (vowls-server-shutdown server)
        (let ((results (vow-all-settled (list first (vowls-request server 'fake/log nil)))))
          (list (mapcar (lambda (result) (car (plist-get result :reason)))
                        (vowls-tests--wait results 1))
                (vowls-server-status server)
                (length (vowls-server--queue server))))))))

(defun vowls-tests--disable-before-open ()
  "Return the documents opened after disabling the mode while initializing."
  (let ((vowls-tests--wait-for-open nil))
    (vowls-tests--with-buffer (list (vowls-tests--contact :hold ["initialize"])) "a"
      (let ((server (car vowls--servers)))
        (unwind-protect
            (progn
              (vowls-mode -1)
              (vowls-tests--release server "initialize")
              (plist-get (vowls-tests--log server) :opened))
          (delete-process (vowls--server-process server)))))))

(cort-deftest vowls/startup
  '((:equal (vowls-tests--startup-failure nil) '(vowls-server-exited t exited nil 0 nil vowls-server-exited))
    (:equal (vowls-tests--startup-failure t) '(vowls-server-exited t exited nil 0 nil vowls-server-exited))
    (:equal (vowls-tests--startup-timeout) '((vowls-timeout vowls-cancelled) starting 0))
    (:equal (vowls-tests--shutdown-during-startup) '((vowls-server-exited vowls-server-exited) shutdown 0))
    (:eq (vowls-tests--disable-before-open) [])))

(defun vowls-tests--completion-shape (shape provider)
  "Return the completion candidates and answer count for SHAPE and PROVIDER."
  (vowls-tests--with-buffer
      (list (vowls-tests--contact :completion_shape shape :completion_provider provider
                                  :completion [(:label "fred")])) "fr"
    (goto-char (point-max))
    (let* ((this-command 'completion-at-point)
           (vowls-completion-wait 2)
           (capf (vowls-completion-at-point)))
      (list (mapcar #'substring-no-properties (and capf (all-completions "fr" (nth 2 capf))))
            (length (and capf (vowls--session-answers vowls--completion-session)))))))

(defun vowls-tests--resolve-on-exit (state &optional multiline)
  "Complete a candidate with resolve in STATE; return buffer and request count.
When MULTILINE is non-nil, the completion adds a line above the resolve edit."
  (vowls-tests--with-buffer
      (list (vowls-tests--contact :hold ["completionItem/resolve"]
                                  :completion (if multiline [(:label "foobar" :insertText "foobar\nextra")]
                                                [(:label "foobar")])
                                  :resolve_edits (vector (if multiline
                                                             (vowls-tests--edit '(2 . 0) '(2 . 3) "new")
                                                           (vowls-tests--edit '(0 . 0) '(0 . 0) "import foobar")))))
      (if multiline "\nfoo\nold\n" "\nfoo")
    (forward-line 1)
    (end-of-line)
    (let* ((server (car vowls--servers))
           (this-command 'completion-at-point)
           (vowls-completion-wait 2)
           (vowls-completion-resolve-prefetch 0)
           (capf (vowls-completion-at-point))
           (candidate (car (all-completions "foo" (nth 2 capf))))
           (exit (plist-get (nthcdr 3 capf) :exit-function))
           (session vowls--completion-session))
      (when state
        (let ((probe (vowls--completion-resolve candidate (vowls--session-resolved session))))
          (if (eq state 'pending)
              (cl-assert (eq (vow-state probe) 'pending))
            (vowls-tests--release server "completionItem/resolve")
            (vowls-tests--wait probe))))
      (delete-region (nth 0 capf) (nth 1 capf))
      (insert candidate)
      (funcall exit candidate 'finished)
      (funcall exit candidate 'exact)
      (vowls-tests--release server "completionItem/resolve")
      (cl-assert (vowls-tests--wait-until (lambda ()
                                           (string-match-p (if multiline "new" "import ") (buffer-string)))))
      (list (buffer-substring-no-properties (point-min) (point-max))
            (cl-count "completionItem/resolve" (plist-get (vowls-tests--log server) :methods)
                      :test #'equal)))))

(defun vowls-tests--completion-range (kind)
  "Return the text after a CAPF completion with an edit of KIND."
  (let* ((start '(:line 0 :character 0))
         (finish (if (eq kind 'insert) 3 10))
         (range (list :start start :end (list :line 0 :character finish)))
         (edit (pcase kind
                 ('replace (list :range range))
                 ('insert (list :insert range :replace (list :start start :end '(:line 0 :character 9))))))
         (item (append '(:label "foobar")
                       (when edit (list :textEdit (append edit '(:newText "bar")))))))
    (vowls-tests--with-buffer (list (vowls-tests--contact :completion (vector item)))
        (if (eq kind 'replace) "foo.suffix keep" "foosuffix keep")
      (goto-char 4)
      (let* ((this-command 'completion-at-point)
             (vowls-completion-wait 2)
             (capf (vowls-completion-at-point))
             (candidate (car (all-completions "foo" (nth 2 capf)))))
        (delete-region (nth 0 capf) (nth 1 capf))
        (insert candidate)
        (funcall (plist-get (nthcdr 3 capf) :exit-function) candidate 'finished)
        (buffer-string)))))

(defun vowls-tests--wait-interrupted ()
  "Return results and timeouts when input interrupts the three bounded waits."
  (vowls-tests--with-buffer
      (list (vowls-tests--contact :hold ["textDocument/completion" "textDocument/documentSymbol"]))
      "fr"
    (let ((this-command 'completion-at-point)
          (vowls-completion-wait 0.2)
          calls)
      (cl-letf (((symbol-function 'vow-wait-while-no-input)
                 (lambda (_vow timeout)
                   (push timeout calls)
                   (signal 'vow-interrupted nil))))
        (list (and (vowls-completion-at-point) t)
              (vowls--wait (vow-resolved t) 0.4)
              (vowls-imenu-create-index)
              (nreverse calls))))))

(cort-deftest vowls/completion-exit
  '((:equal (vowls-tests--completion-shape "array" (make-hash-table)) '(("fred") 1))
    (:equal (vowls-tests--completion-shape "array" :json-false) '(nil 0))
    (:equal (vowls-tests--completion-shape "null" (make-hash-table)) '(nil 1))
    (:equal (vowls-tests--resolve-on-exit nil) '("import foobar\nfoobar" 1))
    (:equal (vowls-tests--resolve-on-exit 'pending) '("import foobar\nfoobar" 1))
    (:equal (vowls-tests--resolve-on-exit 'resolved) '("import foobar\nfoobar" 1))
    (:equal (vowls-tests--resolve-on-exit 'pending t) '("\nfoobar\nextra\nnew\n" 1))
    (:equal (vowls-tests--completion-range 'replace) "bar keep")
    (:equal (vowls-tests--completion-range 'insert) "barsuffix keep")
    (:equal (vowls-tests--completion-range nil) "foobar keep")
    (:equal (vowls-tests--wait-interrupted) '(t input nil (0.2 0.4 1.0)))))

(defun vowls-tests--eldoc-compose (strategy)
  "Return the strategy, Vowls hooks, Flymake calls and docs shown using STRATEGY."
  (let ((eldoc-documentation-strategy (or strategy #'eldoc-documentation-default)))
    (vowls-tests--with-buffer
        (list (vowls-tests--contact :name "A")
              (vowls-tests--contact :name "B")) "f(a, b)\n"
      (goto-char 3)
      (let* ((flymake (symbol-function 'flymake-eldoc-function))
             (calls 0)
             (shown nil)
             (eldoc-display-functions
              (list (lambda (docs _) (setq shown (mapcar (lambda (doc)
                                                           (substring-no-properties (car doc)))
                                                         docs))))))
        (cl-letf (((symbol-function 'flymake-eldoc-function)
                   (lambda (&rest args) (cl-incf calls) (apply flymake args))))
          (eldoc--invoke-strategy nil)
          (cl-assert (vowls-tests--wait-until (lambda () (= (length shown) 2)) 1))
          (list eldoc-documentation-strategy (seq-take eldoc-documentation-functions 2)
                calls (sort shown #'string<)))))))

;; VOWLS-03
(defun vowls-tests--eldoc-restore (eldoc)
  "Return ElDoc state after `vowls-mode' toggles with `eldoc-mode' ELDOC."
  (let ((eldoc-documentation-strategy #'eldoc-documentation-default))
    (vowls-tests--with-buffer (list (vowls-tests--contact)) "a\n"
      (vowls-mode -1)
      (kill-local-variable 'eldoc-documentation-strategy)
      ;; `eldoc-mode' stays off in buffers without a source of documentation.
      (add-hook 'eldoc-documentation-functions #'ignore nil t)
      (eldoc-mode (if eldoc 1 -1))
      (vowls-mode 1)
      (let ((during (list (local-variable-p 'eldoc-documentation-strategy) (and eldoc-mode t))))
        (vowls-mode -1)
        (list during
              (list (local-variable-p 'eldoc-documentation-strategy) (and eldoc-mode t)))))))

(cort-deftest vowls/eldoc-restore
  '((:equal (vowls-tests--eldoc-restore nil) '((t t) (nil nil)))
    (:equal (vowls-tests--eldoc-restore t) '((t t) (nil t)))))

(defun vowls-tests--eldoc-empty (stale)
  "Return the callbacks of a hover request with an empty or STALE response."
  (vowls-tests--with-buffer
      (list (vowls-tests--contact :hold ["textDocument/hover"] :hover (if stale "docs" " ")))
      "abc"
    (let ((server (car vowls--servers)) callbacks)
      (vowls-eldoc-hover (lambda (text) (push text callbacks)))
      (when stale (forward-char 1))
      (vowls-tests--release server "textDocument/hover")
      (vowls-tests--wait-until (lambda () callbacks) 1)
      callbacks)))

(cort-deftest vowls/eldoc-compose
  '((:equal (vowls-tests--eldoc-compose nil)
            '(eldoc-documentation-compose-eagerly (vowls-eldoc-signature vowls-eldoc-hover)
              1 ("A hover\nB hover" "f(a, b)")))
    (:equal (vowls-tests--eldoc-compose #'eldoc-documentation-compose)
            '(eldoc-documentation-compose (vowls-eldoc-signature vowls-eldoc-hover)
              1 ("A hover\nB hover" "f(a, b)")))
    (:equal (vowls-tests--eldoc-empty nil) '(nil))
    (:equal (vowls-tests--eldoc-empty t) '(nil))))

(defun vowls-tests--tab-xref ()
  "Return the character column and match face bounds of a location after a tab."
  (vowls-tests--with-buffer (list (vowls-tests--contact)) "\tfoo\n"
    (let* ((server (car vowls--servers))
           (location (list :uri (vowls-path-to-uri file)
                           :range '(:start (:line 0 :character 1) :end (:line 0 :character 4))))
           (xref (car (vowls--xrefs-in-file file (list (cons location server)))))
           (summary (xref-item-summary xref)))
      (list (xref-file-location-column (xref-item-location xref))
            (get-text-property 0 'face summary)
            (get-text-property 1 'face summary)))))

(defun vowls-tests--references-restart ()
  "Return whether back-to-back reference searches preserve the latest results."
  (vowls-tests--with-buffer (list (vowls-tests--contact)) "a\nb\n"
    (let* ((server (car vowls--servers))
           (convert (symbol-function 'vowls--xrefs-async))
           (vowls--partial-result-handlers (make-hash-table :test #'equal))
           requests delayed rendered
           (vowls-references-functions
            (list (lambda (xrefs done)
                    (push (cons done (mapcar (lambda (xref)
                                               (xref-location-line (xref-item-location xref)))
                                             xrefs))
                          rendered)))))
      (unwind-protect
          (cl-letf (((symbol-function 'vowls--request-all)
                     (lambda (_feature _method params token)
                       (pcase-let ((`(,vow ,resolve ,_) (vow-with-resolvers)))
                         (push (list token resolve (plist-get (funcall params server) :partialResultToken))
                               requests)
                         vow)))
                    ((symbol-function 'vowls--xrefs-async)
                     (lambda (results name)
                       (let ((xrefs (funcall convert results name)))
                         (if (and (= (length requests) 1) rendered)
                             (pcase-let ((`(,vow ,resolve ,_) (vow-with-resolvers)))
                               (setq delayed (lambda () (funcall resolve xrefs)))
                               vow)
                           xrefs)))))
            (vowls-find-references)
            (pcase-let* ((`(,first ,resolve ,partial) (car requests))
                         (xref-buffer (get-buffer xref-buffer-name))
                         (locations (vector (vowls-tests--location 0))))
              (funcall (gethash partial vowls--partial-result-handlers) server locations)
              (cl-assert (vowls-tests--wait-until (lambda () rendered) 2))
              (cl-assert (eq (buffer-local-value 'vowls--references-token xref-buffer) first))
              (funcall resolve (list (cons server locations)))
              (cl-assert (vowls-tests--wait-until (lambda () delayed) 1))
              (vowls-find-references)
              (pcase-let ((`(,second ,latest ,_) (car requests)))
                (funcall latest (list (cons server (vector (vowls-tests--location 1)))))
                (cl-assert (vowls-tests--wait-until (lambda () (car-safe (car rendered))) 1))
                (funcall delayed)
                (vowls-tests--wait (vow-delay 0))
                (kill-buffer xref-buffer)
                (list (vowls-token-cancelled first)
                      (vowls-token-cancelled second)
                      (reverse rendered)))))
        (when-let* ((xref-buffer (get-buffer xref-buffer-name))) (kill-buffer xref-buffer))))))

(cort-deftest vowls/references-restart
  '((:equal (vowls-tests--tab-xref) '(1 nil xref-match))
    (:equal (vowls-tests--references-restart) '(t t ((nil 1) (t 2))))))

(defun vowls-tests--eglot-fallback ()
  "Return the lazy Eglot load count around custom and fallback lookups."
  (let* ((require-library (symbol-function 'require))
         (loads 0)
         (vowls-server-programs '((text-mode . ("custom")))))
    (cl-letf (((symbol-function 'require)
               (lambda (feature &rest args)
                 (when (eq feature 'eglot) (cl-incf loads))
                 (apply require-library feature args))))
      (list (vowls--lookup 'text-mode nil) loads
            (let ((result (vowls--lookup 'rust-mode nil)))
              (and (featurep 'eglot) (cadr result) (car result)))
            (>= loads 1)))))

(defun vowls-tests--imenu-cancel ()
  "Return the imenu index and any unhandled rejections after cancelling a request."
  (vowls-tests--with-buffer
      (list (vowls-tests--contact :hold ["textDocument/documentSymbol"])) "x\nfred\n"
    (let* ((server (car vowls--servers))
           warnings
           (vow-unhandled-rejection-function (lambda (vow) (push (vow-value vow) warnings)))
           (first (vowls--imenu-request)))
      (insert "y")
      (let ((second (vowls--imenu-request)))
        (vowls-tests--release server "textDocument/documentSymbol")
        (cl-assert (vowls-tests--wait-until (lambda () (eq (vow-state second) 'fulfilled)) 1))
        (list (vow-state first) (mapcar #'car (cdr vowls--imenu-index)) warnings)))))

(cort-deftest vowls/setup
  '((:equal (vowls-tests--eglot-fallback) '(("text" ("custom")) 0 "rust" t))
    (:eq (default-value 'vowls-server-programs) nil)
    (:equal (vowls--contacts (lambda () '("zero")) 'project) '(("zero")))
    (:equal (vowls--contacts (lambda (&optional interactive)
                               (list (if interactive "interactive" "one"))) 'project) '(("one")))
    (:equal (vowls--contacts (lambda (&optional _interactive project) (list project)) "two") '(("two")))
    (:equal (vowls-tests--imenu-cancel) '(fulfilled ("fred") nil))))

;;; Remote files

(require 'tramp)

(dolist (method '(("vowlsdirect" (tramp-direct-async ("-c"))) ("vowlstty")))
  (add-to-list 'tramp-methods
               `(,(car method)
                 (tramp-login-program "/bin/sh")
                 (tramp-login-args (("-i")))
                 ,@(cdr method)
                 (tramp-remote-shell "/bin/sh")
                 (tramp-remote-shell-args ("-c"))
                 (tramp-connection-timeout 10)))
  (add-to-list 'tramp-default-host-alist
               (list (format "\\`%s\\'" (car method)) nil (system-name))))

(defmacro vowls-tests--remotely (form)
  "Return the values of FORM with remote files, with and without a tty."
  `(let ((tramp-verbose 1) (enable-remote-dir-locals nil) (project-find-functions nil))
     (mapcar (lambda (remote)
               (let ((vowls-tests--remote remote))
                 ,form))
             '("/vowlsdirect::" "/vowlstty::"))))

(defun vowls-tests--both (value)
  "Return the list of VALUE twice."
  (list value value))

(cort-deftest vowls/remote
  '((:equal (vowls-tests--remotely (vowls-tests--sync "utf-16")) (vowls-tests--both t))
    (:equal (vowls-tests--remotely (vowls-tests--references)) (vowls-tests--both '(3 t)))
    (:equal (vowls-tests--remotely (vowls-tests--partial-references)) (vowls-tests--both 2))
    (:equal (vowls-tests--remotely (vowls-tests--diagnostics)) (vowls-tests--both '(1 2)))
    (:equal (vowls-tests--remotely (vowls-tests--rename)) (vowls-tests--both "barney x\n"))
    (:equal (vowls-tests--remotely (vowls-tests--code-action "Shout")) (vowls-tests--both "SHOUT x\n"))
    (:equal (vowls-tests--remotely (vowls-tests--code-action "Apply")) (vowls-tests--both "applied x\n"))
    (:equal (vowls-tests--remotely (vowls-tests--symbols)) (vowls-tests--both (vowls-tests--symbols)))
    (:equal (vowls-tests--remotely (vowls-tests--eldoc)) (vowls-tests--both (vowls-tests--eldoc)))
    (:equal (vowls-tests--remotely (vowls-tests--slow-definition)) (vowls-tests--both '(t 1)))
    (:equal (vowls-tests--remotely (vowls-tests--format-on-save nil))
            (vowls-tests--both (vowls-tests--format-on-save nil)))
    (:equal (vowls-tests--remotely (vowls-tests--complete-fast))
            (vowls-tests--both (vowls-tests--complete-fast)))))

(defun vowls-tests--remote-long ()
  "Return whether a long text with wide characters reaches the server unchanged."
  (vowls-tests--with-buffer (list (vowls-tests--contact)) "x\n"
    (insert (mapconcat (lambda (n) (format "%d あ😀\r\t\x04 ~.\n" n)) (number-sequence 1 3000) ""))
    (equal (vowls-tests--server-text (car vowls--servers)) (buffer-string))))

(defun vowls-tests--remote-unvisited ()
  "Return the lines of references in remote files no buffer visits."
  (vowls-tests--with-buffer (list (vowls-tests--contact)) "x\n"
    (let ((other (expand-file-name "o'th er あ.txt" default-directory))
          (server (car vowls--servers)))
      (with-temp-file other (insert "1\nあ fred\n\n7\nlast あ"))
      (mapcar (lambda (xref) (list (substring-no-properties (xref-item-summary xref))
                                   (xref-location-line (xref-item-location xref))
                                   (equal (xref-location-group (xref-item-location xref)) other)))
              (vowls-tests--wait
               (vowls--xrefs-async
                (list (cons server
                            (mapcar (lambda (line)
                                      (list :uri (vowls-path-to-uri other)
                                            :range (list :start (list :line line :character 0)
                                                         :end (list :line line :character 1))))
                                    '(4 1 3))))
                "x"))))))

(defun vowls-tests--remote-watch ()
  "Return the changes of the files of a remote directory the server is told."
  (vowls-tests--with-buffer (list (vowls-tests--contact :watch t)) "x\n"
    (let* ((server (car vowls--servers))
           (key (cons server "watch"))
           (file (expand-file-name "new.txt" dir))
           (seen nil))
      (vowls-tests--wait-until (lambda () (gethash key vowls--file-watches)) 5)
      (cl-letf* ((notify (symbol-function 'vowls--file-changed))
                 ((symbol-function 'vowls--file-changed)
                  (lambda (server event regexps)
                    (when (equal (nth 2 event) file) (cl-pushnew (nth 1 event) seen))
                    (funcall notify server event regexps))))
        (accept-process-output nil 1.5)
        (write-region "a" nil file nil 'silent)
        (vowls-tests--wait-until (lambda () (memq 'created seen)) 10)
        (write-region "abc" nil file nil 'silent)
        (vowls-tests--wait-until (lambda () (memq 'changed seen)) 10)
        (delete-file file)
        (vowls-tests--wait-until (lambda () (memq 'deleted seen)) 10)
        (list (length seen)
              (and (seq-contains-p (plist-get (vowls-tests--log server) :methods)
                                   "workspace/didChangeWatchedFiles")
                   t))))))

(defun vowls-tests--remote-commands ()
  "Return the number of TRAMP commands sent while editing a remote file."
  (let ((count 0) (commands nil))
    (vowls-tests--with-buffer
        (list (vowls-tests--contact
               :references (vector (vowls-tests--location 0) (vowls-tests--location 1))
               :diagnostics (vector (list :range (vowls-tests--range 0) :message "a" :severity 1))))
        "fred\nb\n"
      (let ((counter (lambda (_vec command &rest _) (cl-incf count) (push command commands)))
            (other (concat vowls-tests--remote (file-local-name dir) "/other.txt"))
            (server (car vowls--servers))
            (done nil))
        (with-temp-file other (insert "a\nb\n"))
        (insert " ")
        (advice-add 'tramp-send-command :before counter)
        (unwind-protect
            (progn
              (goto-char (point-max))
              (insert "more")
              (vowls-tests--server-text server)
              (vowls-tests--wait-until (lambda () vowls--diagnostics))
              (let ((remote-file-name-inhibit-cache t)
                    (flymake-diagnostic-functions (mapcar #'cdr vowls--flymake-backends)))
                (flymake-start)
                (vowls-tests--wait-until #'flymake-diagnostics))
              (vowls-eldoc-hover (lambda (&rest _) (setq done t)))
              (vowls-tests--wait-until (lambda () done))
              (vowls-rename "barney")
              (vowls-tests--wait-until (lambda () (save-excursion (goto-char (point-min))
                                                                  (looking-at-p "barney"))))
              (vowls-tests--wait
               (vowls--xrefs-async
                (list (cons server (list (list :uri (vowls-path-to-uri other)
                                               :range (vowls-tests--range 1)))))
                "x")))
          (advice-remove 'tramp-send-command counter))))
    (or commands count)))

(defun vowls-tests--fast-watch-script ()
  "Return `vowls--watch-script' with a short poll interval."
  (cl-assert (string-search "sleep 2 " vowls--watch-script))
  (string-replace "sleep 2 " "sleep 0.2 " vowls--watch-script))

(defun vowls-tests--remote-marker-lines ()
  "Return the lines of two requests sent at once, one for control characters."
  (vowls-tests--with-buffer (list (vowls-tests--contact)) "x\n"
    (let ((odd (expand-file-name "odd.txt" default-directory))
          (plain (expand-file-name "plain.txt" default-directory)))
      (with-temp-file odd (insert "x\2\ny\n\2\n\1\nz\n"))
      (with-temp-file plain (insert "a\nb\n"))
      (let ((first (vowls--remote-lines (list (list odd 0 1 2 3 4))))
            (second (vowls--remote-lines (list (list plain 1)))))
        (list (cdar (vowls-tests--wait first)) (cdar (vowls-tests--wait second)))))))

(defun vowls-tests--git-directories ()
  "Return the directories Git reports whose names it quotes without -z."
  (vowls-tests--with-buffer (list (vowls-tests--contact)) "x\n"
    (let ((names '("ascii" "日本" "q\"x"))
          (default-directory (file-name-as-directory dir)))
      (cl-assert (zerop (call-process "git" nil nil nil "init" "-q" (file-local-name dir))))
      (dolist (name names)
        (make-directory name)
        (write-region "a" nil (expand-file-name "a.txt" name) nil 'silent))
      (let ((found (vowls-tests--wait
                    (vowls--watch-git-directories (car vowls--servers) default-directory))))
        (mapcar (lambda (name)
                  (and (member (file-name-as-directory (expand-file-name name)) found) t))
                names)))))

(defun vowls-tests--watch-missing-directories (names)
  "Return the directories inotifywait gets for NAMES, of which only \"here\" exists."
  (let* ((dir (make-temp-file "vowls-test" t))
         (stub (expand-file-name "inotifywait" dir))
         (output ""))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "here" dir))
          (with-temp-file stub
            (insert "#!/bin/sh\nfor d; do case $d in /*) echo \"${d##*/}\";; esac; done\necho end\n"))
          (set-file-modes stub #o755)
          (let* ((process-environment
                  (cons (format "PATH=%s:%s" dir (getenv "PATH")) process-environment))
                 (process (make-process :name "vowls-watch-missing" :noquery t
                                        :connection-type 'pipe
                                        :command (list "/bin/sh" "-c" vowls--watch-script)
                                        :filter (lambda (_ string)
                                                  (setq output (concat output string))))))
            (process-send-string
             process (concat (mapconcat (lambda (name) (expand-file-name name dir)) names "\n")
                             "\n\n"))
            (when (member "here" names)
              (vowls-tests--wait-until (lambda () (string-search "end\n" output))))
            (process-send-eof process)
            (vowls-tests--wait-until (lambda () (not (process-live-p process))))
            output))
      (delete-directory dir t))))

(cort-deftest vowls/remote-io
  '((:equal (vowls-tests--remotely (vowls-tests--remote-long)) (vowls-tests--both t))
    (:equal (vowls-tests--remotely (vowls-tests--remote-unvisited))
            (vowls-tests--both '(("last あ" 5 t) ("あ fred" 2 t) ("7" 4 t))))
    (:equal (let ((vowls--watch-script (vowls-tests--fast-watch-script)))
              (vowls-tests--remotely (vowls-tests--remote-watch)))
            (vowls-tests--both '(3 t)))
    (:equal (vowls-tests--remotely (vowls-tests--remote-commands)) (vowls-tests--both 0))
    (:equal (vowls-tests--remotely (vowls-tests--remote-marker-lines))
            (vowls-tests--both '(((0 . "x\2") (1 . "y") (2 . "\2") (3 . "\1") (4 . "z"))
                                 ((1 . "b")))))
    (:equal (vowls-tests--git-directories) '(t t t))
    (:equal (vowls-tests--remotely (vowls-tests--git-directories)) (vowls-tests--both '(t t t)))
    (:equal (vowls-tests--watch-missing-directories '("gone" "here" "lost")) "here\nend\n")
    (:equal (vowls-tests--watch-missing-directories '("gone")) "")))

(defun vowls-tests--vow-token ()
  "Return whether a vow token cancels a vowls request and vice versa."
  (vowls-tests--with-buffer (list (vowls-tests--contact :hold ["textDocument/hover"])) "x"
    (let* ((server (car vowls--servers))
           (token (vow-token-create))
           (request (vowls-request server :textDocument/hover (vowls-position-params server)
                                   :token token))
           (other (vowls-token-create))
           (delay (vow-delay 60 nil other)))
      (vow-token-cancel token)
      (vowls-token-cancel other)
      (list (vowls-token-cancelled token)
            (condition-case err (vowls-tests--wait request) (vowls-cancelled (car err)))
            (condition-case err (vowls-tests--wait delay) (vow-cancelled (vowls-cancelled-p err)))))))

(defun vowls-tests--remote-run ()
  "Return Unicode output and the rejection reason from the shell runner."
  (list (vowls-tests--wait
         (vowls--remote-run temporary-file-directory "IFS= read -r s; printf '%s' \"$s\"" "あ"))
        (vowls-tests--wait
         (vow-catch (vowls--remote-run temporary-file-directory "printf 'bad' >&2; exit 2" "")
                    #'identity))))

(cort-deftest vowls/vow-interop
  '((:equal (vowls-tests--vow-token) '(t vowls-cancelled t))
    (:equal (vowls-tests--remote-run) '("あ" (vowls-remote-failed "bad")))))

(defun vowls-tests--hover-markdown ()
  "Return the hover text, summary and styling for a Markdown response."
  (vowls-tests--with-buffer
      (list (vowls-tests--contact
             :hover_contents
             (list :kind "markdown"
                   :value (concat "\n```rust\nfn f() -> u32\n```\n\n"
                                  "# Usage\nCall `f()` for **a value**. [Docs](https://example.org)"))))
      "fn f() {}\n"
    (let ((eldoc-echo-area-use-multiline-p nil) body summary)
      (vowls-eldoc-hover
       (lambda (text &rest options)
         (setq body text summary (plist-get options :echo))))
      (cl-assert (vowls-tests--wait-until (lambda () body) 2))
      (list (substring-no-properties body)
            (substring-no-properties summary)
            (get-text-property 0 'face summary)
            (mapcar (lambda (text) (get-text-property (string-search text body) 'face body))
                    '("Usage" "f() for" "a value" "Docs"))
            (get-text-property (string-search "Docs" body) 'help-echo body)))))

(cort-deftest vowls/hover-markdown
  '((:equal (vowls-tests--hover-markdown)
            '("fn f() -> u32\n\nUsage\nCall f() for a value. Docs" "fn f() -> u32"
              fixed-pitch (bold fixed-pitch bold link) "https://example.org"))
    (:equal (vowls--markup-string [(:language "elisp" :value "(+ 1 2)") "**Sum**"
                                   (:kind "plaintext" :value "`raw`")])
            "(+ 1 2)\nSum\n`raw`")
    (:eq (get-text-property 0 'face (vowls--markup-string '(:language "elisp" :value "`code`")))
         'fixed-pitch)))

(defun vowls-tests--diagnostic-params (message &rest version)
  "Return a diagnostics notification with MESSAGE and optional VERSION plist."
  (append (vowls-text-document)
          (list :diagnostics (vector (list :range (vowls-tests--range 0)
                                           :severity 1 :message message)))
          version))

(defun vowls-tests--diagnostics-versions ()
  "Return backend, reporting and version handling results for push diagnostics."
  (vowls-tests--with-buffer
      (list (vowls-tests--contact :name "allowed")
            (append (vowls-tests--contact :name "excluded") '(:vowls-features (:hover))))
      "abc\n"
    (pcase-let* ((`(,server ,excluded) vowls--servers)
                 (backend (alist-get server vowls--flymake-backends))
                 (flymake-diagnostic-functions (list backend)))
      (flymake-start)
      (let ((reported (memq backend (flymake-reporting-backends))))
        (insert "x")
        (vowls-tests--wait (vowls-request excluded 'fake/publish
                                         (vowls-tests--diagnostic-params "excluded")))
        (vowls--diagnostics-notification
         server 'textDocument/publishDiagnostics (vowls-tests--diagnostic-params "new" :version 2))
        (vowls--diagnostics-notification
         server 'textDocument/publishDiagnostics (vowls-tests--diagnostic-params "older" :version 1))
        (cl-assert (vowls-tests--wait-until (lambda () (assq server vowls--diagnostics)) 2))
        (let ((latest (mapcar #'flymake-diagnostic-message (flymake-diagnostics))))
          (vowls-tests--wait (vowls-request server 'fake/publish
                                           (vowls-tests--diagnostic-params "stale" :version 0)))
          (cl-assert (vowls-tests--wait-until (lambda () (null vowls--diagnostics-timer)) 2))
          (let ((after-stale (mapcar #'flymake-diagnostic-message (flymake-diagnostics))))
            (vowls-tests--wait (vowls-request server 'fake/publish
                                             (vowls-tests--diagnostic-params "unversioned" :version nil)))
            (cl-assert (vowls-tests--wait-until (lambda () (null vowls--diagnostics-timer)) 2))
            (list (and reported t)
                  (alist-get excluded vowls--flymake-backends)
                  (assq excluded vowls--diagnostics)
                  latest after-stale
                  (mapcar #'flymake-diagnostic-message (flymake-diagnostics)))))))))

(cort-deftest vowls/diagnostics-versions
  '((:equal (vowls-tests--diagnostics-versions)
            '(t nil nil ("new") ("new") ("unversioned")))))

(defun vowls-tests--reconnect ()
  "Crash a shared server twice, testing automatic and manual reconnection."
  (let ((vowls-autoreconnect 1)
        (vowls--reconnect-attempts (make-hash-table :test #'equal)))
    (vowls-tests--with-buffer
        (list (vowls-tests--contact :diagnostics
                                   (vector (list :range (vowls-tests--range 0) :message "check"))))
        "abc\n"
      (let* ((source (current-buffer))
             (server (car vowls--servers))
             (key (vowls--server-key (vowls-server-project server) (vowls-server-contact server)))
             (backend (alist-get server vowls--flymake-backends))
             (other-file (expand-file-name "other.txt" dir))
             (other nil))
        (with-temp-file other-file (insert "other\n"))
        (unwind-protect
            (progn
              (setq other (find-file-noselect other-file))
              (with-current-buffer other
                (text-mode)
                (vowls-ensure)
                (cl-assert (equal vowls--opened (list server))))
              (puthash key (list (- (float-time) 61)) vowls--reconnect-attempts)
              (delete-process (vowls--server-process server))
              (insert "x")
              (cl-assert (vowls-tests--wait-until
                          (lambda () (and vowls--opened (not (memq server vowls--opened)))) 3))
              (let* ((replacement (car vowls--opened))
                     (cleanup (and (not (fboundp backend))
                                   (not (gethash server vowls--flymake-backend-names))
                                   (not (assq server vowls--flymake-backends))
                                   (not (assq server vowls--flymake-reporters))
                                   (with-current-buffer other
                                     (and (not (assq server vowls--flymake-backends))
                                          (not (memq backend flymake-diagnostic-functions))))))
                     (both-open (with-current-buffer other
                                  (eq replacement (car vowls--opened))))
                     (synced (equal (vowls-tests--server-text replacement) "xabc\n"))
                     (reported (and (vowls-tests--wait-until #'flymake-diagnostics 2) t)))
                (delete-process (vowls--server-process replacement))
                (cl-assert (vowls-tests--wait-until
                            (lambda () (eq (vowls-server-status replacement) 'exited)) 2))
                (let ((limited (and (= (length (gethash key vowls--reconnect-attempts)) 1)
                                    (eq replacement (car vowls--servers)))))
                  (vowls-reconnect)
                  (cl-assert (vowls-tests--wait-until
                              (lambda () (with-current-buffer source vowls--opened)) 3))
                  (list cleanup both-open synced reported limited
                        (with-current-buffer other
                          (and vowls--opened (not (memq replacement vowls--opened))))))))
          (when (buffer-live-p other) (kill-buffer other)))))))

(defun vowls-tests--no-reconnect (intentional)
  "Return the reconnect count after an INTENTIONAL exit or a disabled crash."
  (let ((vowls-autoreconnect (and intentional 3))
        (vowls--reconnect-attempts (make-hash-table :test #'equal)))
    (vowls-tests--with-buffer (list (vowls-tests--contact)) "abc\n"
      (let ((server (car vowls--servers)))
        (if intentional (vowls-server-shutdown server) (delete-process (vowls--server-process server)))
        (cl-assert (vowls-tests--wait-until (lambda () (eq (vowls-server-status server) 'exited)) 2))
        (hash-table-count vowls--reconnect-attempts)))))

(defun vowls-tests--change-servers ()
  "Return the connections and documents after reconfiguring and stopping a server."
  (let ((removed (vowls-tests--contact :name "removed"))
        (retained (vowls-tests--contact :name "retained")))
    (vowls-tests--with-buffer (list removed retained) "original"
      (let* ((old (car vowls--servers))
             (keep (cadr vowls--servers))
             (other-file (expand-file-name "other.txt" dir))
             (other nil))
        (with-temp-file other-file (insert "other"))
        (unwind-protect
            (progn
              (setq other (find-file-noselect other-file))
              (with-current-buffer other
                (text-mode)
                (vowls-ensure))
              (dolist (server (list old keep))
                (vowls--inlay-paint [(:position (:line 0 :character 1) :label "hint" :kind 1)]
                                   server (point-min) (point-max)))
              (let ((vowls-server-programs (list (cons 'text-mode (list retained)))))
                (vowls-ensure))
              (goto-char (point-max))
              (insert " edit")
              (let ((detached (null (vowls-tests--server-text old)))
                    (synced (vowls-tests--server-text keep))
                    (backend-removed (null (assq old vowls--flymake-backends)))
                    (hints (vowls-tests--inlay-labels))
                    (shared (with-current-buffer other (vowls-tests--server-text old))))
                (vowls-shutdown old)
                (list detached synced backend-removed hints shared
                      (with-current-buffer other
                        (and vowls-mode (equal vowls--opened (list keep)))))))
          (when (buffer-live-p other) (kill-buffer other))
          (when (process-live-p (vowls--server-process old))
            (delete-process (vowls--server-process old))))))))

(cort-deftest vowls/change-servers
  '((:equal (vowls-tests--change-servers) '(t "original edit" t ("hint") "other" t))))

(defun vowls-tests--server-buffers-distinct ()
  "Return whether servers with the same executable have separate JSON-RPC buffers."
  (vowls-tests--with-buffer
      (list (vowls-tests--contact :name "first") (vowls-tests--contact :name "second"))
      "abc"
    (cl-loop for getter in (list (lambda (server) (process-buffer (vowls--server-process server)))
                                 #'jsonrpc-stderr-buffer #'jsonrpc-events-buffer)
             collect (let ((buffers (mapcar getter vowls--servers)))
                       (and (cl-every #'buffer-live-p buffers)
                            (not (eq (car buffers) (cadr buffers))))))))

(cort-deftest vowls/server-buffers-distinct
  '((:equal (vowls-tests--server-buffers-distinct) '(t t t))))

(defun vowls-tests--shutdown-ignoring-exit ()
  "Return non-nil if shutdown stops a server which ignores exit."
  (vowls-tests--with-buffer (list (vowls-tests--contact :ignore_exit t)) "abc"
    (let* ((server (car vowls--servers))
           (process (vowls--server-process server)))
      (vowls-server-shutdown server)
      (and (vowls-tests--wait-until (lambda () (eq (vowls-server-status server) 'exited)) 4)
           (not (process-live-p process))))))

(cort-deftest vowls/shutdown-ignoring-exit
  '((:eq (vowls-tests--shutdown-ignoring-exit) t)))

(cort-deftest vowls/reconnect
  '((:equal (vowls-tests--reconnect) '(t t t t t t))
    (:eql (vowls-tests--no-reconnect t) 0)
    (:eql (vowls-tests--no-reconnect nil) 0)))

(defun vowls-tests--inlay-labels ()
  "Return the labels of the inlay hints in the current buffer."
  (sort (cl-loop for o in (overlays-in (point-min) (point-max))
                 when (overlay-get o 'vowls-inlay-server)
                 collect (substring-no-properties (overlay-get o 'after-string)))
        #'string<))

(defun vowls-tests--multi-inlay ()
  "Return the two servers' hints, then remove the first server's hints."
  (vowls-tests--with-buffer
      (list (vowls-tests--contact :inlay_label "A" :hold ["textDocument/inlayHint"])
            (vowls-tests--contact :inlay_label "B" :hold ["textDocument/inlayHint"]))
      "abc\n"
    (setq-local vowls-inlay-hints t)
    (save-window-excursion
      (let ((window (selected-window)) (source (current-buffer)))
        (set-window-buffer window source)
        (with-temp-buffer (vowls--inlay-request window))
        (let ((requested (length vowls--inlay-tokens)))
          (dolist (server vowls--servers) (vowls-tests--release server "textDocument/inlayHint"))
          (cl-assert (vowls-tests--wait-until (lambda () (= (length (vowls-tests--inlay-labels)) 2)) 2))
          (let ((before (vowls-tests--inlay-labels)))
            (vowls--inlay-paint [] (car vowls--servers) (point-min) (point-max))
            (list requested before (vowls-tests--inlay-labels))))))))

(cort-deftest vowls/multi-inlay
  '((:equal (vowls-tests--multi-inlay) '(2 ("A" "B") ("B")))))

(defun vowls-tests--semantic-refresh ()
  "Return clipped token faces, fallback routing and the state after a null reply."
  (vowls-tests--with-buffer
      (list (append (vowls-tests--contact :semantic_tokens [] :semantic_range_only t)
                    '(:vowls-priority 1))
            (vowls-tests--contact :semantic_tokens [0 2 2 0 0 0 4 2 0 0]))
      "a bcde gh"
    (setq-local vowls-semantic-tokens t)
    (let ((range-only (car vowls--servers)) (full (cadr vowls--servers)))
      (vowls-tests--wait (vowls--semantic-request))
      (vowls--semantic-paint 1 4)
      (let ((faces (mapcar (lambda (pos) (get-text-property pos 'face)) '(3 4 7)))
            (received (eq full (plist-get vowls--semantic :server)))
            (unsupported (seq-contains-p (plist-get (vowls-tests--log range-only) :methods)
                                         "textDocument/semanticTokens/full")))
        (cl-letf (((symbol-function 'vowls-request) (lambda (&rest _) (vow-resolved nil))))
          (vowls-tests--wait (vowls--semantic-request)))
        (list faces received unsupported vowls--semantic vowls--semantic-pending)))))

(defun vowls-tests--semantic-rename ()
  "Return whether reopening the document cancels a pending semantic request."
  (vowls-tests--with-buffer
      (list (vowls-tests--contact :semantic_tokens [0 0 1 0 0]
                                 :hold ["textDocument/semanticTokens/full"]))
      "abc"
    (setq-local vowls-semantic-tokens t)
    (let* ((server (car vowls--servers))
           (request (vowls--semantic-request))
           (token (cdr vowls--semantic-pending)))
      (set-visited-file-name (expand-file-name "renamed.txt" dir) t)
      (vowls-tests--release server "textDocument/semanticTokens/full")
      (vowls-tests--wait request)
      (list (vowls-token-cancelled token) vowls--semantic vowls--semantic-pending))))

(cort-deftest vowls/semantic-refresh
  '((:equal (vowls-tests--semantic-refresh)
            '((vowls-semantic-variable nil nil) t nil nil nil))
    (:equal (vowls-tests--semantic-rename) '(t nil nil))))

(defun vowls-tests--semantic-crash ()
  "Return the semantic tokens that remain after their server has crashed."
  (let ((vowls-autoreconnect nil))
    (vowls-tests--with-buffer (list (vowls-tests--contact :semantic_tokens [0 0 1 0 0])) "abc"
      (setq-local vowls-semantic-tokens t)
      (vowls--semantic-request)
      (cl-assert (vowls-tests--wait-until (lambda () (plist-get vowls--semantic :data)) 2))
      (let ((server (car vowls--servers)))
        (delete-process (vowls--server-process server))
        (cl-assert (vowls-tests--wait-until (lambda () (eq (vowls-server-status server) 'exited)) 2))
        (plist-get vowls--semantic :data)))))

(cort-deftest vowls/semantic-crash
  '((:eq (vowls-tests--semantic-crash) nil)))

(defun vowls-tests--inlay-windows ()
  "Return the ranges and hints for two distant views of one buffer."
  (vowls-tests--with-buffer (list (vowls-tests--contact)) (make-string 80 ?\n)
    (setq-local vowls-inlay-hints t)
    (save-window-excursion
      (let* ((source (current-buffer))
             (left (selected-window))
             (right (split-window-right))
             ranges)
        (set-window-buffer left source)
        (set-window-buffer right source)
        (set-window-start left 1)
        (set-window-start right 51)
        (cl-letf (((symbol-function 'window-end)
                   (lambda (window &optional _) (+ (window-start window) 10)))
                  ((symbol-function 'vowls-request)
                   (lambda (_server _method params &rest _)
                     (let ((range (plist-get params :range)))
                       (push (mapcar (lambda (key) (plist-get (plist-get range key) :line))
                                     '(:start :end))
                             ranges))
                     (vow-resolved [(:position (:line 0 :character 0) :label "hint" :kind 1)]))))
          (vowls--inlay-request left))
        (cl-assert (vowls-tests--wait-until (lambda () (null vowls--inlay-tokens)) 2))
        (list (sort ranges (lambda (a b) (< (car a) (car b))))
              (vowls-tests--inlay-labels))))))

(cort-deftest vowls/inlay-windows
  '((:equal (vowls-tests--inlay-windows) '(((0 10) (50 60)) ("hint")))))

(defun vowls-tests--duplicate-code-actions ()
  "Return the result of choosing the second of two identically named actions."
  (let ((choices '(("Fix (server)" one :title "Fix") ("Fix (server)" two :title "Fix"))))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt candidates &rest _)
                 (caar (last candidates)))))
      (car (vowls--choose-code-action choices nil)))))

(cort-deftest vowls/duplicate-code-actions
  '((:eq (vowls-tests--duplicate-code-actions) 'two)))

(defun vowls-tests--code-action-abandon (quit)
  "Return the source text and wire cancellations after QUIT or disabling the mode."
  (vowls-tests--with-buffer (list (vowls-tests--contact :hold ["textDocument/codeAction"]))
      "greet"
    (let ((server (car vowls--servers)))
      (vowls-code-action-quickfix (point) (point))
      (if quit
          (let ((this-command 'keyboard-quit))
            (run-hooks 'pre-command-hook))
        (vowls-mode -1))
      (vowls-tests--release server "textDocument/codeAction")
      (let ((log (vowls-tests--log server)))
        (vowls-tests--wait (vow-delay 0))
        (list (buffer-string) (length (plist-get log :cancelled)))))))

(cort-deftest vowls/code-action-abandon
  '((:equal (vowls-tests--code-action-abandon t) '("greet" 1))
    (:equal (vowls-tests--code-action-abandon nil) '("greet" 1))))

(defun vowls-tests--watch-request (server id method params)
  "Send a watch request from SERVER with ID, METHOD and PARAMS."
  (vowls-tests--wait
   (vowls-request server 'fake/request (list :id id :method method :params params)))
  (cl-assert (vowls-tests--wait-until
              (lambda ()
                (seq-contains-p (plist-get (vowls-tests--log server) :methods)
                                (concat "response:" id))) 2)))

(defun vowls-tests--relative-watch ()
  "Return the watched directory, matching events and descriptor cleanup."
  (vowls-tests--with-buffer (list (vowls-tests--contact)) "x"
    (let* ((server (car vowls--servers))
           (base (file-name-as-directory (expand-file-name "scope" dir)))
           (watcher (list :globPattern (list :baseUri (list :uri (vowls-path-to-uri base) :name "scope")
                                             :pattern "**/{x*,y?}.txt")
                          :kind 5))
           (method "workspace/didChangeWatchedFiles")
           (registration (list :registrations (vector (list :id "rel" :method method
                                                             :registerOptions (list :watchers (vector watcher))))))
           (unregistration (vector (list :id "rel" :method method)))
           (key (cons server "rel"))
           callbacks removed directories)
      (make-directory base)
      (cl-letf (((symbol-function 'file-notify-add-watch)
                 (lambda (directory _flags callback)
                   (let ((descriptor (gensym "watch")))
                     (push directory directories)
                     (push (cons descriptor callback) callbacks)
                     descriptor)))
                ((symbol-function 'file-notify-rm-watch)
                 (lambda (descriptor) (push descriptor removed))))
        (vowls-tests--watch-request server "register-a" "client/registerCapability" registration)
        (cl-assert (vowls-tests--wait-until (lambda () (gethash key vowls--file-watches)) 2))
        (let ((old (car callbacks)))
          (vowls-tests--watch-request server "register-b" "client/registerCapability" registration)
          (cl-assert (vowls-tests--wait-until (lambda () (gethash key vowls--file-watches)) 2))
          (let ((current (car callbacks)))
            (funcall (cdr old) (list (car old) 'created (expand-file-name "xold.txt" base)))
            (dolist (test '((created "xyz.txt") (changed "xyz.txt") (deleted "nested/y1.txt")
                            (created "y12.txt") (created "../xoutside.txt")))
              (funcall (cdr current)
                       (list (car current) (car test) (expand-file-name (cadr test) base))))
            (let ((changes (plist-get (vowls-tests--log server) :watched)))
              (vowls-tests--watch-request server "unregister-a" "client/unregisterCapability"
                                          (list :unregisterations unregistration))
              (vowls-tests--watch-request server "register-c" "client/registerCapability" registration)
              (cl-assert (vowls-tests--wait-until (lambda () (gethash key vowls--file-watches)) 2))
              (vowls-tests--watch-request server "unregister-b" "client/unregisterCapability"
                                          (list :unregistrations unregistration))
              (list (equal directories (list base base base))
                    (mapcar (lambda (change)
                              (cons (file-relative-name (vowls-uri-to-path (plist-get change :uri) server) base)
                                    (plist-get change :type)))
                            changes)
                    (equal removed (mapcar #'car callbacks))
                    (gethash key vowls--file-watches 'missing)))))))))

(cort-deftest vowls/relative-watch
  '((:equal (vowls-tests--relative-watch)
            '(t (("xyz.txt" . 1) ("nested/y1.txt" . 3)) t missing))))

(defun vowls-tests--default-completion ()
  "Return the fuzzy input after using the default completion UI."
  (vowls-tests--with-buffer
      (list (vowls-tests--contact :completion [(:label "fb_x") (:label "foo_bar")]))
      "fb"
    (goto-char (point-max))
    (vowls-completion-at-point)
    (cl-assert (vowls-tests--wait-until (lambda () (vowls--session-answers vowls--completion-session)) 2))
    (let ((completion-at-point-functions '(vowls-completion-at-point))
          (this-command 'completion-at-point))
      (cl-letf (((symbol-function 'minibuffer-message) #'ignore)
                ((symbol-function 'completion--message) #'ignore))
        (completion-at-point)))
    (buffer-string)))

(defun vowls-tests--session-order (groups input)
  "Return the candidates for INPUT of servers that answered with GROUPS in order."
  (mapcar #'substring-no-properties
          (vowls--session-candidates
           (vowls--session-create
            :answers (reverse
                      (seq-map-indexed
                       (lambda (group server)
                         (cons server
                               (vowls--answer-create
                                :candidates (mapcar (lambda (s)
                                                      (propertize s 'vowls-filter s 'vowls-sort "x"))
                                                    group))))
                       groups)))
           input)))

(defun vowls-tests--long-candidates-time ()
  "Return whether long candidates without a match are filtered quickly."
  (let ((candidates (make-list 20 (make-string 40 ?a)))
        (start (float-time)))
    (list (vowls-tests--session-order (list candidates) "aaaab")
          (< (- (float-time) start) 0.2))))

(cort-deftest vowls/session-candidates
  '((:equal (vowls-tests--session-order '(("fb" "fa" "fc") ("fz" "fy")) "f")
            '("fb" "fa" "fc" "fz" "fy"))
    (:equal (vowls-tests--session-order '(("fb" "fa") ("fz" "fy")) "") '("fb" "fa" "fz" "fy"))
    (:equal (vowls-tests--session-order
             (list (list (concat (make-string 40 ?a) "_x_y") (make-string 40 ?a) "a_xy")) "axy")
            (list "a_xy" (concat (make-string 40 ?a) "_x_y")))
    (:equal (vowls-tests--long-candidates-time) '(nil t))))

(cort-deftest vowls/default-completion
  '((:equal (vowls-tests--default-completion) "fb")
    (:equal (vowls-passthrough-try-completion "fb" '("fb_x" "foo_bar") nil 1) '("fb" . 1))
    (:equal (vowls-passthrough-try-completion "FB" '("fb_xy" "fb_xz") nil 2) '("fb_x" . 4))))

(defun vowls-tests--teardown ()
  "Return whether disabling vowls releases timers, markers and requests."
  (vowls-tests--with-buffer (list (vowls-tests--contact)) "abc\n"
    (let* ((variables '(vowls--send-timer vowls--propertize-timer vowls--format-retry-timer
                        vowls--save-format-timer vowls--display-timer))
           (timers (mapcar (lambda (_) (run-at-time 60 nil #'ignore)) variables))
           (imenu-token (vowls-token-create))
           (inlay-token (vowls-token-create))
           (server (car vowls--servers))
           (marker (point-marker)))
      (when vowls--display-timer (cancel-timer vowls--display-timer))
      (cl-mapc #'set variables timers)
      (setq vowls--line-cache (cons marker 0)
            vowls--imenu-token imenu-token
            vowls--inlay-tokens (list (cons server inlay-token)))
      (vowls-snapshot)
      (vowls-mode -1)
      (unwind-protect
          (list (cl-notany #'symbol-value variables)
                (cl-notany (lambda (timer) (memq timer timer-list)) timers)
                (marker-buffer marker)
                (vowls-token-cancelled imenu-token)
                (vowls-token-cancelled inlay-token)
                vowls--snapshots
                vowls--server-versions)
        (vowls-server-shutdown server)))))

(defun vowls-tests--did-save (sync)
  "Return the number of didSave notifications and text sent for SYNC."
  (vowls-tests--with-buffer (list (vowls-tests--contact :sync sync)) "abc\n"
    (save-restriction
      (narrow-to-region 2 3)
      (vowls--did-save))
    (let ((saves (plist-get (vowls-tests--log (car vowls--servers)) :saves)))
      (list (length saves) (and (> (length saves) 0) (plist-get (aref saves 0) :text))))))

(cort-deftest vowls/teardown-and-save
  '((:equal (vowls-tests--teardown) '(t t nil t t nil nil))
    (:equal (vowls-tests--did-save '(:change 2)) '(0 nil))
    (:equal (vowls-tests--did-save '(:change 2 :save :json-false)) '(0 nil))
    (:equal (vowls-tests--did-save '(:change 2 :save t)) '(1 nil))
    (:equal (vowls-tests--did-save '(:change 2 :save (:includeText t))) '(1 "abc\n"))
    (:equal (vowls-tests--did-save 2) '(1 nil))))

(defun vowls-tests--prepare-rename (result &optional errorp)
  "Return the interactive rename's initial text and state for RESULT or ERRORP."
  (vowls-tests--with-buffer
      (list (apply #'vowls-tests--contact
                   (when result (list :prepare_rename result :prepare_rename_error
                                      (if errorp t :json-false)))))
      "fred\n"
    (let (initial)
      (cl-letf (((symbol-function 'read-from-minibuffer)
                 (lambda (_prompt name &rest _) (setq initial name) "new")))
        (condition-case err
            (progn
              (call-interactively #'vowls-rename)
              (cl-assert (vowls-tests--wait-until (lambda () (equal (buffer-string) "new\n")) 2)))
          (user-error
           (setq initial (cadr err)))))
      (let ((methods (plist-get (vowls-tests--log (car vowls--servers)) :methods)))
        (list initial (seq-contains-p methods "textDocument/prepareRename")
              (seq-contains-p methods "textDocument/rename"))))))

(defun vowls-tests--quickfix (fixes)
  "Return the applied quick fix from FIXES, prompt count and LSP restriction."
  (vowls-tests--with-buffer (list (vowls-tests--contact :quickfixes fixes)) "abc\n"
    (let ((prompts 0))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt choices &rest _)
                   (cl-incf prompts)
                   (cl-assert (= (length choices) 2))
                   (caar choices))))
        (call-interactively #'vowls-code-action-quickfix)
        (cl-assert (vowls-tests--wait-until (lambda () (not (equal (buffer-string) "abc\n"))) 2)))
      (list (buffer-string) prompts
            (plist-get (aref (plist-get (vowls-tests--log (car vowls--servers)) :actions) 0) :only)))))

(cort-deftest vowls/prepare-rename-and-quickfix
  '((:equal (vowls-tests--prepare-rename nil) '("fred" nil t))
    (:equal (vowls-tests--prepare-rename '(:placeholder "hint")) '("hint" t t))
    (:equal (vowls-tests--prepare-rename (vowls-tests--range 0 1 3)) '("re" t t))
    (:equal (vowls-tests--prepare-rename (list :range (vowls-tests--range 0 0 3))) '("fre" t t))
    (:equal (vowls-tests--prepare-rename :null) '("[vowls] Cannot rename the symbol at point" t nil))
    (:equal (vowls-tests--prepare-rename :null t) '("[vowls] Cannot rename the symbol at point" t nil))
    (:equal (vowls-tests--quickfix [(:title "One")]) '("One\n" 0 ["quickfix"]))
    (:equal (vowls-tests--quickfix [(:title "One") (:title "Two" :isPreferred t)])
            '("Two\n" 0 ["quickfix"]))
    (:equal (vowls-tests--quickfix [(:title "One") (:title "Two")]) '("One\n" 1 ["quickfix"]))
    (:eq (lookup-key vowls-mode-map (kbd "C-c C-l .")) #'vowls-code-action-quickfix)
    (:eq (plist-get (plist-get (plist-get (vowls--client-capabilities) :textDocument) :rename)
                    :prepareSupport) t)))

(defun vowls-tests--execute-command-arguments ()
  "Return wire params for commands from code actions and completion."
  (vowls-tests--with-buffer
      (list (vowls-tests--contact
             :completion [(:label "foobar" :command (:title "Complete" :command "fake.arguments"))]))
      "foo"
    (let* ((server (car vowls--servers))
           (this-command 'completion-at-point)
           (vowls-completion-wait 2))
      (dolist (action '((:title "Command" :command "fake.arguments")
                        (:title "Code action" :command (:title "Run" :command "fake.arguments"))
                        (:title "Empty arguments" :command "fake.arguments" :arguments [])
                        (:title "With arguments" :command "fake.arguments" :arguments ["argument"])))
        (vowls-tests--wait (vowls--run-code-action server action nil)))
      (goto-char (point-max))
      (let* ((capf (vowls-completion-at-point))
             (candidate (car (all-completions "foo" (nth 2 capf)))))
        (delete-region (nth 0 capf) (nth 1 capf))
        (insert candidate)
        (funcall (plist-get (nthcdr 3 capf) :exit-function) candidate 'finished))
      (plist-get (vowls-tests--log server) :commands))))

(cort-deftest vowls/execute-command-arguments
  '((:equal (vowls-tests--execute-command-arguments)
            [(:command "fake.arguments")
             (:command "fake.arguments")
             (:command "fake.arguments" :arguments [])
             (:command "fake.arguments" :arguments ["argument"])
             (:command "fake.arguments")])))

(defun vowls-tests--unknown-server-request ()
  "Return the wire response to an unknown server request."
  (vowls-tests--with-buffer (list (vowls-tests--contact)) "abc"
    (let* ((server (car vowls--servers))
           (id "unknown-request")
           response)
      (vowls-tests--wait
       (vowls-request server 'fake/request (list :id id :method "test/unknown" :params [])))
      (cl-assert (vowls-tests--wait-until
                  (lambda ()
                    (setq response
                          (seq-find (lambda (item) (equal (plist-get item :id) id))
                                    (plist-get (vowls-tests--log server) :responses))))))
      (list (plist-get response :jsonrpc) (plist-get response :id)
            (plist-get (plist-get response :error) :code)
            (plist-member response :result)))))

(cort-deftest vowls/unknown-server-request
  '((:equal (vowls-tests--unknown-server-request) '("2.0" "unknown-request" -32601 nil))))

(defun vowls-tests--harness-catches-rejection ()
  "Return non-nil if `vowls-tests--with-buffer' fails on an unhandled rejection."
  (condition-case err
      (progn
        (vowls-tests--with-buffer (list (vowls-tests--contact)) "x"
          (vow-rejected 'injected-unhandled)
          t)
        nil)
    (error
     (and (string-match-p "Unhandled vow rejections" (error-message-string err)) t))))

(defun vowls-tests--harness-catches-timer ()
  "Return non-nil if `vowls-tests--with-buffer' fails on a leaked buffer timer."
  (let (leaked-timer)
    (unwind-protect
        (condition-case err
            (progn
              (vowls-tests--with-buffer (list (vowls-tests--contact)) "x"
                (let ((buf (current-buffer)))
                  (setq leaked-timer (run-at-time 60 nil (lambda () buf)))))
              nil)
          (error
           (and (string-match-p "Leaked timers" (error-message-string err)) t)))
      (when leaked-timer (cancel-timer leaked-timer)))))

(cort-deftest vowls/harness-sanity
  '((:eq (vowls-tests--harness-catches-rejection) t)
    (:eq (vowls-tests--harness-catches-timer) t)))

;;; Batch 2 regression tests (P-06 to P-11)

(defun vowls-tests--dual-workspace-edit ()
  "Verify `:documentChanges' wins over `:changes' and same-beg ordering works."
  (vowls-tests--with-buffer (list (vowls-tests--contact)) "xyz\n"
    (let* ((server (car vowls--servers))
           (uri (vowls-path-to-uri file))
           (ins (vowls-tests--edit '(0 . 0) '(0 . 0) "import; "))
           (dual (list :documentChanges
                       (vector (list :textDocument (list :uri uri :version vowls--version)
                                     :edits (vector ins)))
                       :changes (list (intern (concat ":" uri)) (vector ins)))))
      (vowls-apply-workspace-edit dual server nil)
      (let ((after-dual (buffer-string))
            (case-a (with-temp-buffer
                      (insert "0123456789xyz")
                      (vowls-apply-regions '((11 11 "A") (11 11 "B") (11 14 "BODY")))
                      (buffer-string)))
            (case-b (with-temp-buffer
                      (insert "0123456789xyz")
                      (vowls-apply-regions '((11 14 "BODY") (11 11 "A") (11 11 "B")))
                      (buffer-string)))
            (ws-mixed
             (let ((mixed (list :documentChanges
                                (vector (list :textDocument (list :uri uri :version vowls--version)
                                              :edits (vector (vowls-tests--edit '(0 . 0) '(0 . 8) "PRE ")
                                                             (vowls-tests--edit '(0 . 0) '(0 . 0) "// ")))))))
               (and (vowls-apply-workspace-edit mixed server nil)
                    (buffer-string)))))
        (list after-dual case-a case-b ws-mixed)))))

(defun vowls-tests--shared-rename-and-apply-edit ()
  "Test shared-server rename flush, snapshot scope and mid-typing applyEdit."
  (vowls-tests--with-buffer (list (vowls-tests--contact :rename_all t)) "fred one\n"
    (let* ((server (car vowls--servers))
           (other-file (expand-file-name "second.txt" dir))
           (unrelated-dir (make-temp-file "vowls-unrelated" t))
           (unrelated-file (expand-file-name "u.txt" unrelated-dir))
           other-buf unrelated-buf)
      (with-temp-file other-file (insert "fred two\n"))
      (with-temp-file unrelated-file (insert "other project\n"))
      (unwind-protect
          (progn
            (setq other-buf (find-file-noselect other-file))
            (with-current-buffer other-buf
              (text-mode)
              (vowls-ensure)
              (cl-assert (vowls-tests--wait-until (lambda () (memq server vowls--opened))))
              ;; Leave an unsent change in `other-buf' shifting line 1 down.
              (goto-char (point-min))
              (insert "\n\n"))
            (setq unrelated-buf (find-file-noselect unrelated-file))
            (with-current-buffer unrelated-buf
              (let ((vowls-server-programs (list (cons 'text-mode (list (vowls-tests--contact :name "unrel"))))))
                (text-mode)
                (vowls-ensure)
                (cl-assert (vowls-tests--wait-until (lambda () vowls--opened)))))
            ;; Rename from current buffer while `other-buf' has unsent newlines.
            (vowls-rename "barney")
            (vowls-tests--wait-until (lambda () (string-prefix-p "barney" (buffer-string))) 3)
            (let ((other-after (with-current-buffer other-buf (buffer-string)))
                  (unrel-snaps (length (buffer-local-value 'vowls--snapshots unrelated-buf))))
              ;; Now test `workspace/applyEdit' arriving while unsent typing continues.
              (vowls-send-changes)
              (goto-char (point-min))
              (insert "HEADER\n")
              ;; Server still knows the text BEFORE "HEADER\n" (line 0 = "barney one\n").
              (let* ((uri (vowls-path-to-uri file))
                     (ok-res (vowls--handle-apply-edit
                              server
                              (list :edit (list :changes
                                                (list (intern (concat ":" uri))
                                                      (vector (vowls-tests--edit '(0 . 7) '(0 . 10) "ONE")))))))
                     (text-after-rebase (buffer-string))
                     ;; Now type overlapping line 1 ("barney") without flushing and send conflicting applyEdit.
                     (_ (progn (vowls-send-changes)
                               (goto-char (point-min))
                               (forward-line 1)
                               (delete-char 3)
                               (insert "ZZZ")))
                     (bad-res (vowls--handle-apply-edit
                               server
                               (list :edit (list :changes
                                                 (list (intern (concat ":" uri))
                                                       (vector (vowls-tests--edit '(1 . 0) '(1 . 6) "CONFLICT"))))))))
                (list (buffer-string) other-after unrel-snaps
                      ok-res text-after-rebase
                      (plist-get bad-res :applied)
                      (stringp (plist-get bad-res :failureReason))))))
        (when (buffer-live-p other-buf)
          (with-current-buffer other-buf (set-buffer-modified-p nil))
          (kill-buffer other-buf))
        (when (buffer-live-p unrelated-buf)
          (with-current-buffer unrelated-buf
            (let ((s vowls--servers))
              (set-buffer-modified-p nil)
              (kill-buffer unrelated-buf)
              (dolist (srv s) (ignore-errors (delete-process (vowls--server-process srv)))))))
        (delete-directory unrelated-dir t)))))

(defun vowls-tests--full-format-preserves-positions ()
  "Verify full-document formatting preserves point, marker and overlay."
  (vowls-tests--with-buffer
      (list (vowls-tests--contact
             :formatting (vector (vowls-tests--edit
                                  '(0 . 0) '(2 . 6)
                                  "fn a() {}\nfn target(x: i32) {}\nfn c() {}\n"))))
      "fn   a() {}\nfn target(x: i32) {}\nfn c()\n"
    (forward-line 1)
    (forward-char 3)
    (let ((marker (copy-marker (point)))
          (ov (make-overlay (point) (+ (point) 6))))
      (unwind-protect
          (progn
            (vowls-format-buffer)
            (vowls-tests--wait-until (lambda () (string-prefix-p "fn a()" (buffer-string))) 3)
            (list (line-number-at-pos (point))
                  (- (point) (line-beginning-position))
                  (buffer-substring-no-properties marker (+ marker 6))
                  (buffer-substring-no-properties (overlay-start ov) (overlay-end ov))))
        (set-marker marker nil)
        (delete-overlay ov)))))

(defvar vow--draining)

(defun vowls-tests--code-action-outside-drain (do-quit)
  "Verify `completing-read' runs outside `vow--drain' and handles DO-QUIT."
  (vowls-tests--with-buffer (list (vowls-tests--contact)) "fred x\n"
    (let (draining-inside side-vow-value prompted)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt choices &rest _)
                   (setq prompted t
                         draining-inside (bound-and-true-p vow--draining))
                   (let ((v (vow-delay 0 'drained)))
                     (vowls-tests--wait-until (lambda () (eq (vow-state v) 'fulfilled)) 1)
                     (setq side-vow-value (vow-value v)))
                   (if do-quit
                       (signal 'quit nil)
                     (caar choices)))))
        (vowls-code-actions (point) (point))
        (condition-case nil
            (vowls-tests--wait-until
             (lambda () (if do-quit prompted (string-prefix-p "SHOUT" (buffer-string)))) 3)
          (quit nil))
        (vowls-tests--wait (vow-delay 0))
        (list prompted draining-inside side-vow-value (buffer-string))))))

(defun vowls-tests--window-end-and-unvisit-and-uris ()
  "Test `window-end' nil, unvisiting, unhooked edits and non-file URIs."
  (let (win-ok unvisit-docs tick-ok uri-checks)
    (vowls-tests--with-buffer (list (vowls-tests--contact))
        (concat "abc\n" (make-string 35000 ?x) "\n")
      (let ((server (car vowls--servers))
            (parse-sexp-lookup-properties t))
        (save-window-excursion
          (switch-to-buffer (current-buffer))
          (cl-letf (((symbol-function 'window-end) (lambda (&rest _) nil)))
            (setq win-ok
                  (vowls-apply-workspace-edit
                   (list :documentChanges
                         (vector (vowls-tests--document-edit file vowls--version)))
                   server nil))))
        ;; Unhooked modification behind `inhibit-modification-hooks'.
        (let ((inhibit-modification-hooks t))
          (goto-char (point-min))
          (insert "line0\nline1\n"))
        (goto-char (point-max))
        (insert "tail\n")
        (setq tick-ok (equal (vowls-tests--server-text server) (buffer-string)))
        ;; Non-file URIs in `vowls-uri-to-path', xrefs and diagnostics.
        (setq uri-checks
              (list (vowls-uri-to-path "https://example.org/a.txt" server)
                    (vowls-uri-to-path "untitled:Untitled-1" server)
                    (vowls-uri-to-path "file://localhost/tmp/demo.txt" nil)
                    (vowls-uri-to-path "file://LOCALHOST/tmp/demo.txt" nil)
                    (vowls--group-locations
                     (list (cons server (vector '(:uri "untitled:1"
                                                  :range (:start (:line 0 :character 0)
                                                          :end (:line 0 :character 1)))))))))
        (vowls--diagnostics-notification
         server 'textDocument/publishDiagnostics
         '(:uri "untitled:1" :diagnostics []))
        (vowls-tests--wait (vow-delay 0))))
    (vowls-tests--with-buffer (list (vowls-tests--contact)) "hello\n"
      (let ((server (car vowls--servers)))
        (set-visited-file-name nil t)
        (setq unvisit-docs
              (list vowls-mode
                    (mapcar (lambda (e) (aref e 0))
                            (plist-get (vowls-tests--log server) :documents))))
        (vowls-server-shutdown server)
        (vowls-tests--wait-until (lambda () (eq (vowls-server-status server) 'exited)) 2)))
    (list win-ok tick-ok uri-checks unvisit-docs)))

(defun vowls-tests--unvisited-cleanup-and-ontype ()
  "Test unvisited buffer cleanup on edit error and electric-indent on-type."
  (let (buf-delta ontype-text)
    (vowls-tests--with-buffer (list (vowls-tests--contact)) "abc\n"
      (let* ((server (car vowls--servers))
             (u1 (expand-file-name "unvisited-1.txt" dir))
             (u2 (expand-file-name "unvisited-2.txt" dir))
             (before (length (buffer-list))))
        (with-temp-file u1 (insert "one\n"))
        (with-temp-file u2 (insert "two\n"))
        (let* ((edit (list :documentChanges
                           (vector (list :textDocument (list :uri (vowls-path-to-uri u1))
                                         :edits (vector (vowls-tests--edit '(0 . 0) '(0 . 1) "O")))
                                   (list :textDocument (list :uri (vowls-path-to-uri u2))
                                         :edits (vector (vowls-tests--edit '(0 . 0) '(0 . 2) "A")
                                                        (vowls-tests--edit '(0 . 1) '(0 . 3) "B"))))))
               (applied (vowls-apply-workspace-edit edit server nil)))
          (setq buf-delta (list applied
                                (- (length (buffer-list)) before)
                                (vowls--file-buffer u1)
                                (vowls--file-buffer u2))))))
    (vowls-tests--with-buffer
        (list (vowls-tests--contact
               :on_type_formatting (vector (vowls-tests--edit '(1 . 0) '(1 . 0) "    "))))
        "fn main() {"
      (let ((electric-indent-mode t))
        (goto-char (point-max))
        (let ((last-command-event ?\n))
          (insert "\n")
          (run-hooks 'post-self-insert-hook))
        (vowls-tests--wait-until (lambda () (string-match-p "\n    " (buffer-string))) 3)
        (setq ontype-text (buffer-string))))
    (list buf-delta ontype-text)))

(defun vowls-tests--code-action-resolve-cancel ()
  "Verify token stays live until `codeAction/resolve' finishes."
  (vowls-tests--with-buffer
      (list (vowls-tests--contact :code_action_resolve t
                                  :hold ["codeAction/resolve"]))
      "fred x\n"
    (let ((server (car vowls--servers)))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt choices &rest _)
                   (caar choices))))
        (vowls-code-actions (point) (point))
        (vowls-tests--wait-until
         (lambda () (seq-contains-p (plist-get (vowls-tests--log server) :methods)
                                    "codeAction/resolve"))
         3)
        (let ((token-live (and vowls--code-action-token t))
              (this-command 'keyboard-quit))
          (run-hooks 'pre-command-hook)
          (vowls-tests--release server "codeAction/resolve")
          (vowls-tests--wait (vow-delay 0))
          (list token-live
                vowls--code-action-token
                (length (plist-get (vowls-tests--log server) :cancelled))
                (buffer-string)))))))

(cort-deftest vowls/batch2-edits
  '((:equal (vowls-tests--dual-workspace-edit)
            '("import; xyz\n"
              "0123456789ABBODY"
              "0123456789ABBODY"
              "// PRE xyz\n"))
    (:equal (vowls-tests--shared-rename-and-apply-edit)
            '("HEADER\nZZZney ONE\n" "\n\nbarney two\n" 0
              (:applied t) "HEADER\nbarney ONE\n"
              :json-false t))
    (:equal (vowls-tests--full-format-preserves-positions)
            '(2 3 "target" "target"))
    (:equal (vowls-tests--code-action-outside-drain nil)
            '(t nil drained "SHOUT x\n"))
    (:equal (vowls-tests--code-action-outside-drain t)
            '(t nil drained "fred x\n"))
    (:equal (vowls-tests--code-action-resolve-cancel)
            '(t nil 1 "fred x\n"))
    (:equal (vowls-tests--window-end-and-unvisit-and-uris)
            '(t t ("https://example.org/a.txt" "untitled:Untitled-1"
                   "/tmp/demo.txt" "/tmp/demo.txt" nil)
              (nil ("textDocument/didOpen" "textDocument/didClose"))))
    (:equal (vowls-tests--unvisited-cleanup-and-ontype)
            '((nil 0 nil nil) "fn main() {\n    "))))

;;; Batch 3 regression tests (P-12 to P-15)

(defun vowls-tests--dir-locals-configuration ()
  "Verify dir-local `eglot-workspace-configuration' and `scopeUri' lookup."
  (let* ((proj-dir (make-temp-file "vowls-dirloc-" t))
         (sub-dir (expand-file-name "sub" proj-dir))
         (root-file (expand-file-name "test.txt" proj-dir))
         (sub-file (expand-file-name "child.txt" sub-dir))
         (vowls-workspace-configuration nil)
         (vowls-server-programs (list (cons 'text-mode (list (vowls-tests--contact)))))
         buf)
    (make-directory sub-dir t)
    (with-temp-file (expand-file-name ".dir-locals.el" proj-dir)
      (insert "((text-mode . ((eglot-workspace-configuration . (:fake (:root 1 :nested (:flag t)))))))"))
    (with-temp-file (expand-file-name ".dir-locals.el" sub-dir)
      (insert "((text-mode . ((eglot-workspace-configuration . (:fake (:root 2 :nested (:flag :json-false)))))))"))
    (with-temp-file root-file (insert "hello\n"))
    (with-temp-file sub-file (insert "sub\n"))
    (unwind-protect
        (progn
          (setq buf (find-file-noselect root-file))
          (with-current-buffer buf
            (text-mode)
            (vowls-ensure)
            (cl-assert (vowls-tests--wait-until (lambda () vowls--opened)))
            (let* ((server (car vowls--servers))
                   (id "cfg-1")
                   (items (vector (list :section "fake.root")
                                  (list :scopeUri (vowls-path-to-uri sub-file)
                                        :section "fake.root")
                                  (list :scopeUri (vowls-path-to-uri root-file)
                                        :section "fake.nested.flag")))
                   reply)
              (vowls-tests--wait
               (vowls-request server 'fake/request
                              (list :id id
                                    :method "workspace/configuration"
                                    :params (list :items items))))
              (cl-assert
               (vowls-tests--wait-until
                (lambda ()
                  (setq reply
                        (seq-find (lambda (r) (equal (plist-get r :id) id))
                                  (plist-get (vowls-tests--log server) :responses))))))
              (let ((configs (plist-get (vowls-tests--log server) :configurations)))
                (list (and (> (length configs) 0)
                           (plist-get (aref configs 0) :settings))
                      (plist-get reply :result))))))
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (let ((servers vowls--servers))
            (set-buffer-modified-p nil)
            (kill-buffer buf)
            (dolist (s servers)
              (ignore-errors (delete-process (vowls--server-process s)))))))
      (delete-directory proj-dir t))))

(defun vowls-tests--process-children (pid)
  "Return child PIDs of PID, or nil."
  (when (integerp pid)
    (let ((children-file (format "/proc/%d/task/%d/children" pid pid)))
      (if (file-readable-p children-file)
          (with-temp-buffer
            (insert-file-contents children-file)
            (mapcar #'string-to-number (split-string (buffer-string) " " t)))
        (cl-loop for child in (list-system-processes)
                 when (eql pid (alist-get 'ppid (process-attributes child)))
                 collect child)))))

(defun vowls-tests--watch-cleanup ()
  "Verify remote watch cleans up child processes and polling temp dirs."
  (let* ((watch-dir (make-temp-file "vowls-watch-dir-" t))
         (watch-tmp (make-temp-file "vowls-watch-tmp-" t))
         (bin-dir (make-temp-file "vowls-watch-bin-" t))
         (server-dummy (make-symbol "watch-srv"))
         (key-a (cons server-dummy "a"))
         (key-b (cons server-dummy "b")))
    (unwind-protect
        (progn
          (dolist (tool '("sh" "mktemp" "stat" "find" "awk" "mv" "sleep" "cat" "rm" "kill"))
            (when-let* ((src (executable-find tool)))
              (make-symbolic-link src (expand-file-name tool bin-dir) t)))
          (let* ((proc-a (vowls--remote-watch (list (concat "/vowlsdirect::" watch-dir)) #'ignore))
                 (pid-a (process-id proc-a))
                 (kids-a (vowls-tests--wait-until
                          (lambda () (vowls-tests--process-children pid-a)) 3)))
            (puthash key-a (list proc-a) vowls--file-watches)
            (vowls--unregister-watches key-a)
            (vowls-tests--wait-until
             (lambda ()
               (and (not (process-live-p proc-a))
                    (cl-notany (lambda (p) (file-exists-p (format "/proc/%d" p))) kids-a)))
             3))
          (let* ((process-environment
                  (cons (concat "TMPDIR=" watch-tmp)
                        (cons (concat "PATH=" bin-dir)
                              process-environment)))
                 (proc-b (let ((default-directory watch-dir))
                           (make-process
                            :name "vowls-watch-poll"
                            :buffer nil
                            :noquery t
                            :connection-type 'pipe
                            :coding 'utf-8-unix
                            :command (list (expand-file-name "sh" bin-dir) "-c" vowls--watch-script)))))
            (process-send-string proc-b (concat watch-dir "\n\n"))
            (let* ((created-tmp
                    (vowls-tests--wait-until
                     (lambda () (directory-files watch-tmp nil "\\`tmp\\.")) 3))
                   (pid-b (process-id proc-b))
                   (kids-b (vowls-tests--wait-until
                            (lambda () (vowls-tests--process-children pid-b)) 3)))
              (puthash key-b (list proc-b) vowls--file-watches)
              (vowls--unregister-watches key-b)
              (vowls-tests--wait-until
               (lambda ()
                 (and (not (process-live-p proc-b))
                      (null (directory-files watch-tmp nil "\\`tmp\\."))
                      (cl-notany (lambda (p) (file-exists-p (format "/proc/%d" p))) kids-b)))
               3)
              (list (and created-tmp t)
                    (and kids-b t)
                    (directory-files watch-tmp nil "\\`tmp\\.")))))
      (remhash key-a vowls--file-watches)
      (remhash key-b vowls--file-watches)
      (delete-directory bin-dir t)
      (delete-directory watch-tmp t)
      (delete-directory watch-dir t))))

(defun vowls-tests--lifecycle-and-hook-isolation ()
  "Verify hook error isolation, output-buffer cleanup and shutdown reconnect."
  (let ((vowls-autoreconnect 2)
        (vowls--reconnect-attempts (make-hash-table :test #'equal))
        (bad-hook (lambda (&rest _) (error "User hook boom"))))
    (vowls-tests--with-buffer
        (list (vowls-tests--contact
               :on_type_formatting []
               :completion [(:label "fred")]
               :diagnostics (vector (list :range (vowls-tests--range 0)
                                          :message "err" :severity 1))))
        "fr\n"
      (add-hook 'vowls-server-notification-functions bad-hook)
      (unwind-protect
          (let ((first-server (car vowls--servers)))
            (vowls-tests--wait-until (lambda () vowls--diagnostics) 2)
            (vowls--on-type-server)
            (goto-char 3)
            (vowls-completion-at-point)
            (vowls-tests--wait-until
             (lambda () (and vowls--completion-session
                             (vowls--session-answers vowls--completion-session)))
             2)
            (delete-process (vowls--server-process first-server))
            (let ((cleared-on-crash (and (null vowls--completion-session)
                                         (null vowls--on-type-triggers)
                                         (null (assq first-server vowls--diagnostics)))))
              (let ((log-before vowls--change-log-length))
                (insert "z")
                (cl-assert (= vowls--change-log-length log-before))
                (cl-assert (null vowls--send-timer)))
              (vowls-tests--wait-until
               (lambda () (and vowls--opened (not (memq first-server vowls--opened))))
               3)
              (let ((pat (format "\\` \\*vowls: .*%s.* output\\*\\'"
                                 (regexp-quote (file-name-nondirectory
                                                (directory-file-name dir))))))
                (dotimes (_ 3)
                  (vowls-shutdown)
                  (vowls-tests--wait-until
                   (lambda ()
                     (null (cl-remove-if-not
                            (lambda (b) (string-match-p pat (buffer-name b)))
                            (buffer-list))))
                   2)
                  (vowls-ensure)
                  (vowls-tests--wait-until (lambda () vowls--opened) 2)))
              (let ((ver-before vowls--version))
                (insert "!")
                (let ((ver-edited vowls--version))
                  (vowls-shutdown)
                  (let ((after-shutdown
                         (list (> vowls--version ver-edited)
                               (> ver-edited ver-before)
                               vowls--change-log
                               vowls--change-log-length
                               vowls--uri-cache
                               (hash-table-count vowls--reconnect-attempts)
                               vowls-mode)))
                    (vowls-reconnect)
                    (vowls-tests--wait-until (lambda () (and vowls-mode vowls--opened)) 3)
                    (list cleared-on-crash after-shutdown (and vowls-mode t)))))))
        (remove-hook 'vowls-server-notification-functions bad-hook)))))

(defun vowls-tests--markers-timers-exited-and-snapshots ()
  "Verify marker reuse/free, single timer, server-exited and snapshot release."
  (vowls-tests--with-buffer
      (list (vowls-tests--contact
             :hold ["textDocument/hover"]
             :completion [(:label "foobar")]
             :formatting (vector (vowls-tests--edit '(0 . 0) '(0 . 6) "FOOBAR"))
             :range_formatting (vector (vowls-tests--edit '(0 . 0) '(0 . 6) "foobar"))))
      "foobar\n"
    (let* ((server (car vowls--servers))
           (ident (xref-backend-identifier-at-point 'vowls))
           (point-prop (get-text-property 0 'vowls-point ident))
           (_ (goto-char 3))
           (_ (vowls-completion-at-point))
           (session vowls--completion-session)
           (end-m1 (vowls--session-end session))
           (_ (vowls-completion-at-point))
           (end-m2 (vowls--session-end session))
           (_ (vowls-tests--wait-until (lambda () (vowls--session-answers session)) 2)))
      (vowls--completion-abandon session)
      (setq vowls--completion-session nil)
      (let ((comp-clean (list (eq end-m1 end-m2)
                              (marker-buffer end-m1)
                              vowls--snapshots)))
        (vowls-format-buffer)
        (vowls-tests--wait-until (lambda () (string-prefix-p "FOOBAR" (buffer-string))) 2)
        (let ((snap-after-buf vowls--snapshots))
          (vowls-format-region 1 7)
          (vowls-tests--wait-until (lambda () (string-prefix-p "foobar" (buffer-string))) 2)
          (vowls-tests--wait (vow-delay 0))
          (let ((after-region (list vowls--format-markers vowls--snapshots)))
            (let* ((tok (vowls-token-create))
                   (timed (vowls-request server :textDocument/hover
                                         (vowls-position-params server)
                                         :token tok :timeout 30)))
              (vowls-token-cancel tok)
              (condition-case nil (vowls-tests--wait timed 1) (vowls-cancelled nil))
              (let ((cont-after-cancel (length (jsonrpc--continuations server)))
                    (vowls-autoreconnect nil)
                    (inflight (vowls-request server :textDocument/hover
                                             (vowls-position-params server))))
                (vowls-tests--wait-until
                 (lambda () (= (length (jsonrpc--continuations server)) 1)) 2)
                (delete-process (vowls--server-process server))
                (let ((death-reason
                       (condition-case err
                           (vowls-tests--wait inflight 2)
                         (error (car err)))))
                  (list (integerp point-prop)
                        comp-clean
                        snap-after-buf
                        after-region
                        cont-after-cancel
                        death-reason))))))))))

(cort-deftest vowls/batch3-lifecycle
  '((:equal (vowls-tests--dir-locals-configuration)
            '((:fake (:root 1 :nested (:flag t))) [1 2 t]))
    (:equal (vowls-tests--watch-cleanup)
            '(t t nil))
    (:equal (vowls-tests--lifecycle-and-hook-isolation)
            '(t (t t nil 0 nil 0 nil) t))
    (:equal (vowls-tests--markers-timers-exited-and-snapshots)
            '(t (t nil nil) nil (nil nil) 0 vowls-server-exited))))

;;; Batch 4 regression tests (P-16 to P-19 + snapshot-counts sync)

(defun vowls-tests--snapshot-counts-eviction ()
  "Verify `vowls--snapshot-counts' drops evicted keys when 5+ snapshots are held."
  (with-temp-buffer
    (let (versions)
      (dotimes (i 6)
        (insert (format "%d" i))
        (setq vowls--version (1+ i))
        (push (vowls-snapshot) versions))
      (prog1
          (list (length vowls--snapshots)
                (equal (sort (mapcar #'car vowls--snapshots) #'<)
                       (sort (mapcar #'car vowls--snapshot-counts) #'<)))
        (dolist (v versions)
          (vowls-release-snapshot v))))))

(defun vowls-tests--workspace-symbol-boundaries ()
  "Verify workspace symbol pre-check, styles, omitted range and C-g cancel."
  (let ((no-server-err
         (with-temp-buffer
           (condition-case err
               (progn (vowls-workspace-symbol) nil)
             (user-error (car err))))))
    (vowls-tests--with-buffer
        (list (vowls-tests--contact
               :workspace_symbols [(:name "target")]))
        "first line\nsecond line\n"
      (let* ((server (car vowls--servers))
             (vowls--workspace-symbol-state nil)
             (table (vowls--workspace-symbol-table (current-buffer)))
             (completion-styles '(substring))
             (completion-category-overrides '((vowls-symbol (styles substring))))
             xrefs)
        (vowls-tests--wait-until (lambda () (all-completions "tar" table)) 2)
        (let* ((before-count (cl-count "workspace/symbol"
                                       (plist-get (vowls-tests--log server) :methods)
                                       :test #'equal))
               (bounds (funcall table "tar" nil '(boundaries . "")))
               (test-ok (and (test-completion "target  test.txt" table) t))
               (try-ok (stringp (try-completion "target" table)))
               (after-count (cl-count "workspace/symbol"
                                      (plist-get (vowls-tests--log server) :methods)
                                      :test #'equal)))
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (_prompt tbl &rest _)
                       (car (vowls-tests--wait-until
                             (lambda () (all-completions "tar" tbl)) 2))))
                    ((symbol-function 'xref-show-xrefs)
                     (lambda (fetcher _) (setq xrefs (funcall fetcher)))))
            (vowls-workspace-symbol)
            (vowls-tests--wait-until (lambda () xrefs) 2))
          (let ((jump-line (xref-location-line (xref-item-location (car xrefs))))
                cancel-count)
            (vowls-tests--with-buffer
                (list (vowls-tests--contact :hold ["workspace/symbol"]))
                "x\n"
              (let ((held-srv (car vowls--servers)))
                (cl-letf (((symbol-function 'completing-read)
                           (lambda (_prompt tbl &rest _)
                             (funcall tbl "q" nil t)
                             (vowls-tests--wait-until
                              (lambda ()
                                (seq-contains-p (plist-get (vowls-tests--log held-srv) :methods)
                                                "workspace/symbol"))
                              2)
                             (signal 'quit nil))))
                  (condition-case nil (vowls-workspace-symbol) (quit nil)))
                (vowls-tests--release held-srv "workspace/symbol")
                (setq cancel-count
                      (length (vowls-tests--wait-until
                               (lambda () (plist-get (vowls-tests--log held-srv) :cancelled))
                               2)))))
            (list no-server-err
                  bounds
                  test-ok
                  try-ok
                  (= before-count after-count)
                  jump-line
                  cancel-count)))))))

(defun vowls-tests--completion-boundaries ()
  "Verify multi-server wait, empty labels, snippets, resolve and triggers."
  (let (multi-cands snippet-out resolve-out trigger-kept)
    ;; 1. Auxiliary 0ms empty answer does not abort explicit wait for main server,
    ;;    and empty/whitespace labels are filtered out.
    (vowls-tests--with-buffer
        (list (vowls-tests--contact :name "empty" :completion [])
              (vowls-tests--contact :name "main"
                                    :delays '(:textDocument/completion 0.08)
                                    :completion [(:label "")
                                                 (:label "   ")
                                                 (:label "fred")]))
        "fr"
      (goto-char (point-max))
      (let* ((this-command 'completion-at-point)
             (vowls-completion-wait 2)
             (capf (vowls-completion-at-point)))
        (setq multi-cands
              (mapcar #'substring-no-properties (all-completions "fr" (nth 2 capf))))))
    ;; 2. Snippet fallback when `yas-expand-snippet' exists but `yas-minor-mode' is nil.
    (vowls-tests--with-buffer
        (list (vowls-tests--contact
               :completion [(:label "fn"
                             :insertTextFormat 2
                             :insertText "fn(${1:a\\\\1b}, ${2|opt1,opt2|}, \\$9)$0")]))
        "f"
      (goto-char (point-max))
      (let ((yas-minor-mode nil))
        (ignore yas-minor-mode)
        (cl-letf (((symbol-function 'yas-expand-snippet)
                   (lambda (&rest _) (error "yas-expand-snippet called without mode"))))
          (let* ((this-command 'completion-at-point)
                 (vowls-completion-wait 2)
                 (capf (vowls-completion-at-point))
                 (cand (car (all-completions "f" (nth 2 capf)))))
            (funcall (plist-get (nthcdr 3 capf) :exit-function) cand 'finished)
            (setq snippet-out (buffer-string))))))
    ;; 3. Failed prefetch `completionItem/resolve' clears cache so accept re-resolves.
    (vowls-tests--with-buffer
        (list (vowls-tests--contact
               :resolve_error_once t
               :completion [(:label "foobar")]
               :resolve_edits (vector (vowls-tests--edit '(0 . 0) '(0 . 0) "use foobar;\n"))))
        "foo"
      (goto-char (point-max))
      (let* ((this-command 'completion-at-point)
             (vowls-completion-wait 2)
             (vowls-completion-resolve-prefetch 5)
             (capf (vowls-completion-at-point))
             (cand (car (all-completions "foo" (nth 2 capf))))
             (session vowls--completion-session))
        (vowls--completion-prefetch session (car vowls--servers))
        (vowls-tests--wait-until
         (lambda ()
           (and (seq-contains-p (plist-get (vowls-tests--log (car vowls--servers)) :methods)
                                "completionItem/resolve")
                (null (gethash (get-text-property 0 'vowls-item cand)
                               (vowls--session-resolved session)))))
         2)
        (funcall (plist-get (nthcdr 3 capf) :exit-function) cand 'finished)
        (vowls-tests--wait-until
         (lambda () (string-prefix-p "use foobar;\n" (buffer-string))) 2)
        (setq resolve-out (buffer-string))))
    ;; 4. Trigger prefetch on a symbol-syntax trigger keeps the open session at field start.
    (vowls-tests--with-buffer
        (list (vowls-tests--contact
               :completion_provider '(:triggerCharacters [":"] :resolveProvider t)
               :incomplete t
               :completion [(:label "foo:bar")]))
        ""
      (let ((table (copy-syntax-table (syntax-table))))
        (modify-syntax-entry ?: "_" table)
        (with-syntax-table table
          (insert "foo")
          (vowls-completion-at-point)
          (let ((orig-session vowls--completion-session))
            (insert ":")
            (let ((last-command-event ?:))
              (vowls--completion-prefetch-on-trigger))
            (setq trigger-kept
                  (list (eq orig-session vowls--completion-session)
                        (marker-position (vowls--session-beg vowls--completion-session))))))))
    (list multi-cands snippet-out resolve-out trigger-kept)))

(defun vowls-tests--display-diag-remote-boundaries ()
  "Verify signature, delta recovery, glob, pull diag, xref dedup and tty."
  (let* ((sig-neg (vowls--render-signature
                   '(:signatures [(:label "f(a, b)" :parameters [(:label "a") (:label "b")])]
                     :activeSignature -1 :activeParameter -1)))
         (sig-emoji (vowls--render-signature
                     '(:signatures [(:label "😀(α, β)"
                                     :parameters [(:label [3 4]) (:label [6 7])])]
                       :activeSignature 0 :activeParameter 1)))
         (emoji-hi (cl-loop for i below (length sig-emoji)
                            when (eq (get-text-property i 'face sig-emoji)
                                     'eldoc-highlight-function-argument)
                            collect (aref sig-emoji i)))
         (glob-re (vowls--glob-regexp "src/[abc]/[!a-z].txt"))
         (glob-checks (list (and (string-match-p glob-re "src/b/9.txt") t)
                            (and (string-match-p glob-re "src/d/9.txt") t)
                            (and (string-match-p glob-re "src/b/x.txt") t)
                            (and (string-match-p glob-re "src/b///.txt") t)))
         (empty-line-diag
          (with-temp-buffer
            (insert "\nfoo\n")
            (let ((d (vowls--diagnostic-to-flymake
                      '(:range (:start (:line 0 :character 0)
                                :end (:line 0 :character 0))
                        :severity 1 :message "empty first line")
                      nil)))
              (cons (flymake-diagnostic-beg d) (flymake-diagnostic-end d)))))
         delta-recovered pull-state dedup-result tty-result)
    ;; Semantic delta error recovery + pull diagnostics previousResultId & token cleanup
    ;; + cross-encoding xref deduplication.
    (vowls-tests--with-buffer
        (list (vowls-tests--contact :name "u8" :encoding "utf-8"
                                    :semantic_tokens [0 0 1 0 0])
              (vowls-tests--contact :name "u16" :encoding "utf-16"))
        "あいう fred\n"
      (let ((u8 (car vowls--servers))
            (u16 (cadr vowls--servers)))
        ;; Deduplicate UTF-8 byte col 10 and UTF-16 unit col 4 + unnormalized URI.
        (let* ((dot-uri (concat "file://" (expand-file-name "." dir) "/./test.txt"))
               (xrefs (vowls-tests--wait
                       (vowls--xrefs-soon
                        (list (cons u8 (list (list :uri dot-uri
                                                   :range '(:start (:line 0 :character 10)
                                                            :end (:line 0 :character 14)))))
                              (cons u16 (list (list :uri (plist-get (vowls-text-document) :uri)
                                                    :range '(:start (:line 0 :character 4)
                                                             :end (:line 0 :character 8))))))
                        "fred"))))
          (setq dedup-result
                (list (length xrefs)
                      (xref-file-location-column (xref-item-location (car xrefs))))))
        ;; Semantic delta non-cancel error clears :result-id and reschedules full fetch.
        (setf (vowls-server-capabilities u8)
              (plist-put (copy-sequence (vowls-server-capabilities u8))
                         :semanticTokensProvider
                         '(:legend (:tokenTypes ["variable"] :tokenModifiers [])
                           :full (:delta t))))
        (let ((vowls-semantic-tokens t)
              (calls nil))
          (setq vowls--semantic
                (list :server u8 :version vowls--version :data [0 0 1 0 0]
                      :index (vowls--semantic-index [0 0 1 0 0])
                      :faces (make-hash-table :test #'equal)
                      :result-id "stale-1"))
          (cl-letf (((symbol-function 'vowls-request)
                     (lambda (_srv method params &rest _)
                       (push (cons method (plist-get params :previousResultId)) calls)
                       (if (eq method :textDocument/semanticTokens/full/delta)
                           (vow-rejected '(vowls-server-error -32602 "unknown resultId"))
                         (vow-resolved '(:resultId "fresh-2" :data [0 0 2 0 0]))))))
            (vowls--semantic-request)
            (vowls-tests--wait (vow-delay 0))
            (let ((cleared-id (plist-get vowls--semantic :result-id))
                  (has-timer (timerp vowls--display-timer)))
              (when (timerp vowls--display-timer)
                (cancel-timer vowls--display-timer)
                (setq vowls--display-timer nil))
              (vowls--semantic-request)
              (vowls-tests--wait (vow-delay 0))
              (setq delta-recovered
                    (list cleared-id
                          has-timer
                          (nreverse calls)
                          (plist-get vowls--semantic :result-id)
                          (plist-get vowls--semantic :data))))))
        ;; Pull diagnostics `:previousResultId' and version-mismatch token cleanup.
        (let ((pull-calls nil)
              (hold-resolver nil))
          (setq-local vowls--flymake-reporters (list (cons u16 #'ignore)))
          (cl-letf (((symbol-function 'vowls-request)
                     (lambda (_srv method params &rest _)
                       (push (list method (plist-get params :previousResultId)) pull-calls)
                       (pcase (length pull-calls)
                         (1 (vow-resolved '(:kind "full" :resultId "diag-1" :items [])))
                         (2 (vow-resolved '(:kind "unchanged" :resultId "diag-1")))
                         (_ (pcase-let ((`(,v ,res ,_) (vow-with-resolvers)))
                              (setq hold-resolver res)
                              v))))))
            (vowls--pull-diagnostics u16)
            (vowls-tests--wait (vow-delay 0))
            (vowls--pull-diagnostics u16)
            (vowls-tests--wait (vow-delay 0))
            (vowls--pull-diagnostics u16)
            (setq vowls--version (1+ vowls--version))
            (funcall hold-resolver '(:kind "full" :resultId "diag-stale" :items []))
            (vowls-tests--wait (vow-delay 0))
            (setq pull-state
                  (list (nreverse pull-calls)
                        (alist-get u16 vowls--pull-tokens)
                        (alist-get u16 vowls--pull-result-ids)))))))
    ;; vowlstty `\x06' + Japanese output preservation and single-decoded error text.
    (let* ((tramp-verbose 1)
           (sub (make-temp-file "vowls-tty-" t))
           (tty-dir (concat "/vowlstty::" sub)))
      (unwind-protect
          (setq tty-result
                (list (vowls-tests--wait
                       (vowls--remote-run
                        tty-dir
                        "IFS= read -r s; printf '%s\\006%s' \"$s\" '後半'"
                        "前半"))
                      (vowls-tests--wait
                       (vow-catch
                        (vowls--remote-run tty-dir "printf '失敗エラー' >&2; exit 3" "")
                        (lambda (reason)
                          (list (car reason)
                                (multibyte-string-p (cadr reason))
                                (string-trim (cadr reason))))))))
        (delete-directory sub t)))
    (list (list sig-neg (get-text-property 0 'face sig-neg) emoji-hi)
          glob-checks
          empty-line-diag
          delta-recovered
          pull-state
          dedup-result
          tty-result)))

(defun vowls-tests--xref-context-retry-and-cache ()
  "Verify xref C-g cancel, timeout context guard, retry caps and local file cache."
  (let (quit-cancelled stale-shown cm-count sc-count read-count)
    ;; 1. C-g (`quit') during `vowls--xref-at' cancels in-flight request;
    ;;    timeout handoff drops results when buffer modified before answer arrives.
    (vowls-tests--with-buffer
        (list (vowls-tests--contact :hold ["textDocument/definition"]
                                    :references (vector (vowls-tests--location 0))))
        "fred\n"
      (let ((server (car vowls--servers))
            (ident (xref-backend-identifier-at-point 'vowls)))
        (cl-letf (((symbol-function 'vow-wait-while-no-input)
                   (lambda (_vow _sec)
                     (vowls-tests--wait-until
                      (lambda ()
                        (seq-contains-p (plist-get (vowls-tests--log server) :methods)
                                        "textDocument/definition"))
                      2)
                     (signal 'quit nil))))
          (condition-case nil
              (vowls--xref-at ident :definition :textDocument/definition)
            (quit nil)))
        (vowls-tests--release server "textDocument/definition")
        (setq quit-cancelled
              (length (vowls-tests--wait-until
                       (lambda () (plist-get (vowls-tests--log server) :cancelled))
                       2)))))
    (vowls-tests--with-buffer
        (list (vowls-tests--contact :hold ["textDocument/definition"]
                                    :references (vector (vowls-tests--location 0))))
        "fred\n"
      (let ((server (car vowls--servers))
            (ident (xref-backend-identifier-at-point 'vowls))
            (vowls-xref-wait 0.01)
            (shown nil))
        (cl-letf (((symbol-function 'xref-show-xrefs)
                   (lambda (&rest _) (setq shown t))))
          (condition-case nil
              (vowls--xref-at ident :definition :textDocument/definition)
            (user-error nil))
          ;; Edit buffer after timeout before server answers -> stale result dropped.
          (insert "!")
          (vowls-tests--release server "textDocument/definition")
          (vowls-tests--wait (vow-delay 0.05))
          (setq stale-shown shown))))
    ;; 2. Always-ContentModified (-32801) and always-ServerCancelled (-32802) cap at 1+3=4.
    (vowls-tests--with-buffer
        (list (vowls-tests--contact
               :always_content_modified ["textDocument/hover"]
               :always_server_cancelled ["textDocument/completion"]))
        "fr"
      (let ((server (car vowls--servers)))
        (vowls-tests--wait
         (vowls--request-all :hover :textDocument/hover #'vowls-position-params))
        (setq cm-count (cl-count "textDocument/hover"
                                 (plist-get (vowls-tests--log server) :methods)
                                 :test #'equal))
        (goto-char (point-max))
        (vowls-completion-at-point)
        (vowls-tests--wait-until
         (lambda ()
           (>= (cl-count "textDocument/completion"
                         (plist-get (vowls-tests--log server) :methods)
                         :test #'equal)
               4))
         3)
        (vowls-tests--wait (vow-delay 0.12))
        (setq sc-count (cl-count "textDocument/completion"
                                 (plist-get (vowls-tests--log server) :methods)
                                 :test #'equal))))
    ;; 3. Local unvisited file cache avoids re-reading disk across partial/final renders.
    (vowls-tests--with-buffer (list (vowls-tests--contact)) "x\n"
      (let ((other (expand-file-name "unvisited.txt" dir))
            (server (car vowls--servers))
            (cache (make-hash-table :test #'equal))
            (reads 0))
        (with-temp-file other (insert "alpha\nbeta\n"))
        (let ((results (list (cons server (list (list :uri (vowls-path-to-uri other)
                                                      :range (vowls-tests--range 1)))))))
          (cl-letf* ((orig (symbol-function 'insert-file-contents))
                     ((symbol-function 'insert-file-contents)
                      (lambda (f &rest args)
                        (when (equal (expand-file-name f) other)
                          (cl-incf reads))
                        (apply orig f args))))
            (vowls-tests--wait (vowls--xrefs-async results "beta" cache))
            (vowls-tests--wait (vowls--xrefs-async results "beta" cache))
            (setq read-count reads)))))
    (list quit-cancelled stale-shown cm-count sc-count read-count)))

(cort-deftest vowls/batch4-boundaries
  '((:equal (vowls-tests--snapshot-counts-eviction)
            '(4 t))
    (:equal (vowls-tests--workspace-symbol-boundaries)
            '(user-error nil t t t 1 1))
    (:equal (vowls-tests--completion-boundaries)
            '(("fred")
              "fn(a\\\\1b, opt1, $9)"
              "use foobar;\nfoobar"
              (t 1)))
    (:equal (vowls-tests--display-diag-remote-boundaries)
            '(("f(a, b)" nil (?β))
              (t nil nil nil)
              (1 . 2)
              (nil t ((:textDocument/semanticTokens/full/delta . "stale-1")
                      (:textDocument/semanticTokens/full . nil))
                   "fresh-2" [0 0 2 0 0])
              (((:textDocument/diagnostic nil)
                (:textDocument/diagnostic "diag-1")
                (:textDocument/diagnostic "diag-1"))
               nil "diag-1")
              (1 4)
              ("前半\6後半" (vowls-remote-failed t "失敗エラー"))))
    (:equal (vowls-tests--xref-context-retry-and-cache)
            '(1 nil 4 4 1))))

;;; Batch 5 regression tests (P-20 and P-21)

(defun vowls-tests--ensure-validation-and-lang-ids ()
  "Verify interactive `vowls-ensure' errors, contact warnings and language IDs."
  (let* ((non-file-err
          (with-temp-buffer
            (text-mode)
            (condition-case err
                (progn (call-interactively #'vowls-ensure) nil)
              (user-error (error-message-string err)))))
         (missing-prog-err
          (let ((tmp (make-temp-file "vowls-noprog-"))
                (vowls-server-programs '((text-mode . ("vowls-nonexistent-binary-xyz"))))
                buf)
            (unwind-protect
                (progn
                  (setq buf (find-file-noselect tmp))
                  (with-current-buffer buf
                    (text-mode)
                    (condition-case err
                        (progn (call-interactively #'vowls-ensure) nil)
                      (user-error (error-message-string err)))))
              (when (buffer-live-p buf) (kill-buffer buf))
              (delete-file tmp))))
         (bad-fn-res
          (vowls--contacts (lambda () (error "contact boom")) 'proj))
         (lang-ids
          (unwind-protect
              (progn
                (put 'vowls-custom-test-mode 'eglot-language-id "custom-lsp")
                (list (vowls--language-id 'c++-mode)
                      (vowls--language-id 'c++-ts-mode)
                      (vowls--language-id 'js-mode)
                      (vowls--language-id 'tsx-ts-mode)
                      (vowls--language-id 'sh-mode)
                      (vowls--language-id 'vowls-custom-test-mode)))
            (put 'vowls-custom-test-mode 'eglot-language-id nil)))
         (warnings nil)
         (init-fail-msg nil))
    (cl-letf (((symbol-function 'display-warning)
               (lambda (type msg &rest _)
                 (push (list type msg) warnings))))
      (vowls-tests--with-buffer
          (list (append (vowls-tests--contact)
                        '(:vowls-features (:hover :bogus-feature)
                          :unknown-option 42)))
          "x\n"
        t))
    (let ((vowls-tests--wait-for-open nil)
          (msgs nil))
      (cl-letf* ((orig-msg (symbol-function 'message))
                 ((symbol-function 'message)
                  (lambda (fmt &rest args)
                    (when fmt
                      (push (apply #'format fmt args) msgs))
                    (apply orig-msg fmt args))))
        (vowls-tests--with-buffer
            (list (vowls-tests--contact :initialize_error t))
            "x\n"
          (let ((srv (car vowls--servers)))
            (vowls-tests--wait-until
             (lambda () (eq (vowls-server-status srv) 'exited)) 2)
            (setq init-fail-msg
                  (cl-some (lambda (m)
                             (and (string-match-p "initialize failed:" m)
                                  (string-match-p "See buffer \\*vowls: .* stderr\\*" m)
                                  t))
                           msgs))))))
    (list (and (stringp non-file-err)
               (string-match-p "not visiting a file" non-file-err) t)
          (and (stringp missing-prog-err)
               (string-match-p "Program not found" missing-prog-err)
               (string-match-p "vowls-server-programs" missing-prog-err) t)
          bad-fn-res
          lang-ids
          (length warnings)
          init-fail-msg)))

(defun vowls-tests--location-macros-and-inspector ()
  "Verify `find-function-noselect', inspector record toggle and malformed JSON."
  (require 'find-func)
  (let* ((found-locs
          (mapcar (lambda (sym)
                    (let ((res (find-function-noselect sym)))
                      (and (bufferp (car res))
                           (integerp (cdr res))
                           (string-suffix-p "vowls-xref.el"
                                            (buffer-file-name (car res))))))
                  '(vowls-find-type-definition
                    vowls-find-implementation
                    vowls-find-declaration)))
         (limit-type (get 'vowls-inspector-message-limit 'custom-type))
         insp-ok)
    (let ((vowls-inspector-record-mode nil)
          (vowls-inspector--messages (make-ring 5)))
      (ring-insert vowls-inspector--messages
                   (cons "12:00:00.000  <-- notification srv  broken" "{not valid json"))
      (save-window-excursion
        (unwind-protect
            (progn
              (vowls-inspector)
              (let ((hdr header-line-format)
                    (before-rec vowls-inspector-record-mode))
                (call-interactively (key-binding (kbd "r")))
                (let ((after-rec vowls-inspector-record-mode)
                      (rec-text (and (string-match-p "\\`Recording [^o]" (buffer-string)) t)))
                  (call-interactively (key-binding (kbd "r")))
                  (goto-char (next-button (point-min)))
                  (call-interactively (key-binding (kbd "RET")))
                  (setq insp-ok
                        (list (and (stringp hdr) (string-match-p "r Record" hdr) t)
                              before-rec
                              after-rec
                              (not vowls-inspector-record-mode)
                              rec-text
                              (and (string-match-p "{not valid json" (buffer-string)) t))))))
          (vowls-inspector-record-mode -1)
          (setq vowls-inspector--messages nil)
          (when-let* ((buf (get-buffer "*Vowls Inspector*")))
            (kill-buffer buf)))))
    (list found-locs limit-type insp-ok)))

(cort-deftest vowls/batch5-ux
  '((:equal (vowls-tests--ensure-validation-and-lang-ids)
            '(t t nil ("cpp" "cpp" "javascript" "typescriptreact" "shellscript" "custom-lsp")
              2 t))
    (:equal (vowls-tests--location-macros-and-inspector)
            '((t t t) (integer 1 nil) (t nil t t t t)))))

;;; Batch 6 regression tests, PBT, and boundary scenarios (P-22 and P-23)

(defun vowls-tests--six-lsp-routes ()
  "Verify the 6 LSP routes end-to-end against `fake-server.py'."
  (let (sem-res diag-res fmt-res loc-res ca-res)
    ;; 1. semanticTokens/full -> semanticTokens/full/delta (error recovery + normal delta).
    (vowls-tests--with-buffer
        (list (vowls-tests--contact
               :semantic_tokens [0 0 3 0 0]
               :semantic_delta [(:start 2 :deleteCount 2 :data [4 1])]
               :semantic_delta_error_once t))
        "var x\n"
      (let ((srv (car vowls--servers))
            (vowls-semantic-tokens t))
        (vowls--semantic-request)
        (vowls-tests--wait-until
         (lambda () (equal (plist-get vowls--semantic :result-id) "sem-r1")) 2)
        ;; Trigger delta -> first delta fails (-32602), clears result-id & schedules timer.
        (vowls--semantic-request)
        (vowls-tests--wait-until
         (lambda () (and (null (plist-get vowls--semantic :result-id))
                         (timerp vowls--display-timer)))
         2)
        (cancel-timer vowls--display-timer)
        (setq vowls--display-timer nil)
        ;; Full refetch restores sem-r1, then second delta succeeds -> sem-r2 & [0 0 4 1 0].
        (vowls--semantic-request)
        (vowls-tests--wait-until
         (lambda () (equal (plist-get vowls--semantic :result-id) "sem-r1")) 2)
        (vowls--semantic-request)
        (vowls-tests--wait-until
         (lambda () (equal (plist-get vowls--semantic :result-id) "sem-r2")) 2)
        (setq sem-res
              (list (plist-get vowls--semantic :data)
                    (seq-contains-p (plist-get (vowls-tests--log srv) :methods)
                                    "textDocument/semanticTokens/full/delta")))))
    ;; 2. textDocument/diagnostic (full -> unchanged with previousResultId -> refresh).
    (vowls-tests--with-buffer
        (list (vowls-tests--contact
               :pull_diagnostics
               (vector (list :range (vowls-tests--range 0 0 3)
                             :severity 2 :message "pull warn"))))
        "bad\n"
      (let ((srv (car vowls--servers))
            (trusted-content :all))
        (ignore trusted-content)
        (flymake-start)
        (vowls-tests--wait-until
         (lambda () (equal (alist-get srv vowls--pull-result-ids) "pull-r1")) 2)
        (flymake-start)
        (vowls-tests--wait-until
         (lambda () (>= (length (plist-get (vowls-tests--log srv) :diag_requests)) 2)) 2)
        (setq diag-res
              (list (length (alist-get srv vowls--diagnostics))
                    (plist-get (vowls-tests--log srv) :diag_requests)
                    (and (seq-contains-p (plist-get (vowls-tests--log srv) :methods)
                                         "textDocument/diagnostic")
                         t)))))
    ;; 3. textDocument/rangeFormatting & textDocument/onTypeFormatting (normal + conflict/error).
    (vowls-tests--with-buffer
        (list (vowls-tests--contact
               :content_modified ["textDocument/rangeFormatting"]
               :hold ["textDocument/onTypeFormatting"]
               :range_formatting (vector (vowls-tests--edit '(0 . 0) '(0 . 3) "FOO"))
               :on_type_formatting (vector (vowls-tests--edit '(1 . 0) '(1 . 0) "  "))))
        "foo\nbar\n"
      (let ((srv (car vowls--servers)))
        ;; First rangeFormatting fails with ContentModified (-32801), then retry succeeds.
        (vowls-format-region 1 4)
        (vowls-tests--wait-until (lambda () vowls--format-retry-timer) 2)
        (timer-event-handler vowls--format-retry-timer)
        (vowls-tests--wait-until
         (lambda () (string-prefix-p "FOO\n" (buffer-string))) 2)
        ;; Normal onTypeFormatting applies when buffer version is unchanged.
        (goto-char 8)
        (insert ";")
        (let ((last-command-event ?\;))
          (vowls--on-type-format))
        (vowls-tests--wait-until
         (lambda ()
           (seq-contains-p (plist-get (vowls-tests--log srv) :methods)
                           "textDocument/onTypeFormatting"))
         2)
        (vowls-tests--release srv "textDocument/onTypeFormatting")
        (vowls-tests--wait-until
         (lambda () (equal (buffer-string) "FOO\n  bar;\n")) 2)
        ;; Conflicting onTypeFormatting (user types while request is in flight) is dropped.
        ;; The first release removed the hold for this method, so the answer
        ;; is sent immediately.  Type before waiting for process output so the
        ;; answer is always handled after this change bumps the buffer version.
        (insert ";")
        (let ((last-command-event ?\;))
          (vowls--on-type-format))
        (insert "x")
        (vowls-tests--wait-until
         (lambda ()
           (= (cl-count "textDocument/onTypeFormatting"
                        (plist-get (vowls-tests--log srv) :methods)
                        :test #'equal)
              2))
         2)
        (vowls-tests--wait-until
         (lambda () (= (length (plist-get (vowls-tests--log srv) :on_type_formats)) 2)) 2)
        (vowls-tests--wait (vow-delay 0.05))
        (let ((methods (plist-get (vowls-tests--log srv) :methods)))
          (setq fmt-res
                (list (buffer-string)
                      (length (plist-get (vowls-tests--log srv) :range_formats))
                      (length (plist-get (vowls-tests--log srv) :on_type_formats))
                      (and (seq-contains-p methods "textDocument/rangeFormatting")
                           (seq-contains-p methods "textDocument/onTypeFormatting")
                           t))))))
    ;; 4. textDocument/typeDefinition, implementation, declaration.
    (let* ((d (make-temp-file "vowls-loc-" t))
           (f (expand-file-name "test.txt" d))
           (u (vowls-path-to-uri f))
           (mk (lambda (ln)
                 (vector (list :uri u
                               :range (list :start (list :line ln :character 0)
                                            :end (list :line ln :character 4))))))
           (vowls-server-programs
            (list (cons 'text-mode
                        (list (vowls-tests--contact
                               :locations_by_method
                               (list :textDocument/typeDefinition (funcall mk 0)
                                     :textDocument/implementation (funcall mk 1)
                                     :textDocument/declaration (funcall mk 2)))))))
           buf)
      (with-temp-file f (insert "type\nimpl\ndecl\n"))
      (unwind-protect
          (progn
            (setq buf (find-file-noselect f))
            (with-current-buffer buf
              (text-mode)
              (vowls-ensure)
              (vowls-tests--wait-until (lambda () vowls--opened) 2)
              (goto-char (point-min))
              (let (lines
                    (srv (car vowls--servers)))
                (cl-letf (((symbol-function 'xref-show-xrefs)
                           (lambda (fetcher _)
                             (push (xref-location-line
                                    (xref-item-location (car (funcall fetcher))))
                                   lines))))
                  (vowls-find-type-definition)
                  (vowls-find-implementation)
                  (vowls-find-declaration))
                (let ((methods (plist-get (vowls-tests--log srv) :methods)))
                  (setq loc-res
                        (list (nreverse lines)
                              (mapcar (lambda (m) (and (seq-contains-p methods m) t))
                                      '("textDocument/typeDefinition"
                                        "textDocument/implementation"
                                        "textDocument/declaration"))))))))
        (when (buffer-live-p buf)
          (with-current-buffer buf
            (let ((srvs vowls--servers))
              (kill-buffer buf)
              (dolist (s srvs)
                (ignore-errors (delete-process (vowls--server-process s)))))))
        (delete-directory d t)))
    ;; 5. codeAction/resolve: first error recovers cleanly, second succeeds.
    (vowls-tests--with-buffer
        (list (vowls-tests--contact
               :code_action_resolve t
               :code_action_resolve_error_once t))
        "fred x\n"
      (let ((srv (car vowls--servers)))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_p choices &rest _) (caar choices))))
          (vowls-code-actions (point) (point))
          (vowls-tests--wait-until
           (lambda ()
             (seq-contains-p (plist-get (vowls-tests--log srv) :methods)
                             "codeAction/resolve"))
           2)
          (vowls-tests--wait (vow-delay 0.05))
          (let ((unchanged (buffer-string)))
            (vowls-code-actions (point) (point))
            (vowls-tests--wait-until
             (lambda () (equal (buffer-string) "RESOLVED x\n")) 2)
            (setq ca-res (list unchanged (buffer-string)))))))
    (list sem-res diag-res fmt-res loc-res ca-res)))

(cort-deftest vowls/batch6-lsp-routes
  '((:equal (vowls-tests--six-lsp-routes)
            '(([0 0 4 1 0] t)
              (1 [nil "pull-r1"] t)
              ("FOO\n  bar;;x\n" 1 2 t)
              ((1 2 3) (t t t))
              ("fred x\n" "RESOLVED x\n")))))

;;; Deterministic PBT (P-23)

(defconst vowls-tests--pbt-alphabet
  ["a" "b" "z" " " "\n" "あ" "漢" "😀" "🚀"]
  "Characters spanning ASCII, newlines, 3-byte CJK, and 4-byte emoji.")

(defun vowls-tests--prng-next (state)
  "Advance deterministic 31-bit LCG STATE cell and return a non-negative fixnum."
  (let ((next (logand (+ (* (car state) 1103515245) 12345) #x7fffffff)))
    (setcar state next)
    next))

(defun vowls-tests--prng-int (state bound)
  "Return a deterministic integer in [0, BOUND) from STATE."
  (if (<= bound 1) 0 (mod (vowls-tests--prng-next state) bound)))

(defun vowls-tests--prng-string (state max-len)
  "Generate a multi-encoding string up to MAX-LEN characters from STATE."
  (let ((len (vowls-tests--prng-int state (1+ max-len)))
        parts)
    (dotimes (_ len)
      (push (aref vowls-tests--pbt-alphabet
                  (vowls-tests--prng-int state (length vowls-tests--pbt-alphabet)))
            parts))
    (apply #'concat parts)))

(defun vowls-tests--pbt-move-to-column (seed trials)
  "Compare `vowls--move-to-column' with counting for TRIALS lines from SEED."
  (let ((state (list seed)))
    (with-temp-buffer
      (dotimes (trial trials)
        (erase-buffer)
        (insert (string-replace "\n" "" (vowls-tests--prng-string state 6))
                (make-string (vowls-tests--prng-int state 8) ?x)
                (string-replace "\n" "" (vowls-tests--prng-string state 6))
                "\nnext")
        (goto-char (point-min))
        (goto-char (+ (point) (vowls-tests--prng-int state (line-end-position))))
        (let* ((start (point))
               (column (- (vowls-tests--prng-int state 24) 1))
               (left column))
          (while (and (> left 0) (not (eolp)))
            (setq left (- left (if (> (char-after) #xFFFF) 2 1)))
            (forward-char))
          (let ((want (point)))
            (goto-char start)
            (vowls--move-to-column column 'utf-16)
            (unless (= (point) want)
              (error "Column mismatch (seed=%d trial=%d)" seed trial))))))
    t))

(cort-deftest vowls/move-to-column
  '((:eq (vowls-tests--pbt-move-to-column 7 500) t)))

(defun vowls-tests--pbt-shrink-text (text pred)
  "Shrink TEXT to a minimal counterexample still failing PRED."
  (let ((cur text)
        (improved t))
    (while (and improved (> (length cur) 0))
      (setq improved nil)
      (cl-loop for i below (length cur)
               for cand = (concat (substring cur 0 i) (substring cur (1+ i)))
               when (not (funcall pred cand))
               do (setq cur cand improved t)
               and return nil))
    cur))

(defclass vowls-tests--mock-server ()
  ((position-encoding :initarg :position-encoding :initform 'utf-16
                      :accessor vowls-server-position-encoding)
   (status :initform 'ready :accessor vowls-server-status)
   (capabilities :initform nil :accessor vowls-server-capabilities))
  "Lightweight in-memory server stub for deterministic PBT.")

(defun vowls-tests--pbt-run (&optional seed trials)
  "Run deterministic PBT with SEED and TRIALS (default 240) across 3 properties."
  (let* ((initial-seed (or seed 20261222))
         (count (or trials 240))
         (state (list initial-seed))
         (t0 (float-time))
         (dummy-u8 (vowls-tests--mock-server :position-encoding 'utf-8))
         (dummy-u16 (vowls-tests--mock-server :position-encoding 'utf-16))
         (dummy-u32 (vowls-tests--mock-server :position-encoding 'utf-32))
         (servers (list dummy-u8 dummy-u16 dummy-u32)))
    (dotimes (trial count)
      (let* ((text (vowls-tests--prng-string state 36))
             (srv (nth (mod trial 3) servers)))
        ;; Property 1: UTF-8 / UTF-16 / UTF-32 pos <-> lsp round-trip identity.
        (let ((prop1
               (lambda (s)
                 (with-temp-buffer
                   (insert s)
                   (cl-loop for p from (point-min) to (point-max)
                            always (= p (vowls-lsp-to-pos
                                         (vowls-pos-to-lsp p srv) srv)))))))
          (unless (funcall prop1 text)
            (let ((shrunk (vowls-tests--pbt-shrink-text text prop1)))
              (error "PBT round-trip failed (seed=%d trial=%d enc=%S shrunk=%S)"
                     initial-seed trial (vowls-server-position-encoding srv) shrunk))))
        ;; Property 2 & 3: Non-overlapping commutativity & overlapping atomicity.
        (when (>= (length text) 6)
          (let* ((len (length text))
                 ;; Partition [1, 1+len] into 3 disjoint ordered intervals:
                 ;; server edit A, user edit U, server edit B.
                 (pts (sort (list (1+ (vowls-tests--prng-int state (1+ len)))
                                  (1+ (vowls-tests--prng-int state (1+ len)))
                                  (1+ (vowls-tests--prng-int state (1+ len)))
                                  (1+ (vowls-tests--prng-int state (1+ len)))
                                  (1+ (vowls-tests--prng-int state (1+ len)))
                                  (1+ (vowls-tests--prng-int state (1+ len))))
                            #'<))
                 (a-beg (nth 0 pts)) (a-end (nth 1 pts))
                 (u-beg (nth 2 pts)) (u-end (nth 3 pts))
                 (b-beg (nth 4 pts)) (b-end (nth 5 pts))
                 (a-txt (vowls-tests--prng-string state 5))
                 (u-txt (vowls-tests--prng-string state 5))
                 (b-txt (vowls-tests--prng-string state 5)))
            ;; Only test commutativity when intervals are strictly separated or non-conflicting
            ;; (reminder: 0-length insertion right at `a-end' or strictly after is non-overlapping,
            ;; whereas two 0-length edits at the exact same point only commute if strictly ordered).
            (when (and (< a-end u-beg) (< u-end b-beg))
              (let (via-mapping direct-oracle)
                (with-temp-buffer
                  (insert text)
                  (setq-local vowls--servers (list srv))
                  (setf (vowls-server-status srv) 'ready)
                  (cl-letf (((symbol-function 'jsonrpc-running-p) (lambda (_) t)))
                    (let* ((v0 (vowls-snapshot))
                           (edits (vector
                                   (list :range (vowls-region-to-lsp-range a-beg a-end srv)
                                         :newText a-txt)
                                   (list :range (vowls-region-to-lsp-range b-beg b-end srv)
                                         :newText b-txt))))
                      (vowls--before-change u-beg u-end)
                      (goto-char u-beg)
                      (delete-region u-beg u-end)
                      (insert u-txt)
                      (vowls--after-change u-beg (+ u-beg (length u-txt)) (- u-end u-beg))
                      (when vowls--send-timer
                        (cancel-timer vowls--send-timer)
                        (setq vowls--send-timer nil))
                      (let ((ok (vowls-apply-text-edits edits srv v0)))
                        (vowls-release-snapshot v0)
                        (unless ok
                          (error "PBT non-overlapping edits rejected (seed=%d trial=%d)"
                                 initial-seed trial))
                        (setq via-mapping (buffer-string))))))
                (with-temp-buffer
                  (insert text)
                  ;; Apply B, then U, then A from right to left on original coordinates.
                  (goto-char b-beg) (delete-region b-beg b-end) (insert b-txt)
                  (goto-char u-beg) (delete-region u-beg u-end) (insert u-txt)
                  (goto-char a-beg) (delete-region a-beg a-end) (insert a-txt)
                  (setq direct-oracle (buffer-string)))
                (unless (equal via-mapping direct-oracle)
                  (error "PBT commutativity mismatch (seed=%d trial=%d text=%S got=%S want=%S)"
                         initial-seed trial text via-mapping direct-oracle))))
            ;; Property 3: Overlapping edit leaves buffer and tick strictly untouched.
            (when (< a-beg b-end)
              (let* ((ov-beg a-beg)
                     (ov-end (max (1+ a-beg) (min (1+ len) b-end)))
                     (mid (+ ov-beg (/ (- ov-end ov-beg) 2))))
                (with-temp-buffer
                  (insert text)
                  (setq-local vowls--servers (list srv))
                  (setf (vowls-server-status srv) 'ready)
                  (cl-letf (((symbol-function 'jsonrpc-running-p) (lambda (_) t)))
                    (let* ((v0 (vowls-snapshot))
                           (edits (vector
                                   (list :range (vowls-region-to-lsp-range a-beg a-beg srv)
                                         :newText "PRE")
                                   (list :range (vowls-region-to-lsp-range ov-beg ov-end srv)
                                         :newText "CONFLICT"))))
                      ;; User modifies inside [ov-beg, ov-end).
                      (vowls--before-change mid (min (1+ len) (1+ mid)))
                      (goto-char mid)
                      (delete-region mid (min (1+ len) (1+ mid)))
                      (insert "X")
                      (vowls--after-change mid (1+ mid) (- (min (1+ len) (1+ mid)) mid))
                      (when vowls--send-timer
                        (cancel-timer vowls--send-timer)
                        (setq vowls--send-timer nil))
                      (let* ((before-str (buffer-string))
                             (before-tick (buffer-chars-modified-tick))
                             (applied (vowls-apply-text-edits edits srv v0)))
                        (vowls-release-snapshot v0)
                        (when (or applied
                                  (not (equal (buffer-string) before-str))
                                  (/= (buffer-chars-modified-tick) before-tick))
                          (error "PBT overlap atomicity violated (seed=%d trial=%d)"
                                 initial-seed trial))))))))))))
    (list count (< (- (float-time) t0) 1.0))))

(defun vowls-tests--sigkill-narrowing-and-retoggle ()
  "Verify ready SIGKILL recovery, narrowing invariants, and off-edit-on resync."
  (let (kill-res narrow-res toggle-res)
    ;; 1. Ready SIGKILL (signal 9) + automatic reconnect + post-reconnect sync & hover.
    (let ((vowls-autoreconnect 2)
          (vowls--reconnect-attempts (make-hash-table :test #'equal)))
      (vowls-tests--with-buffer
          (list (vowls-tests--contact :hover "recovered hover"))
          "hello\n"
        (let ((first (car vowls--servers))
              hover-out)
          (signal-process (vowls--server-process first) 9)
          (vowls-tests--wait-until
           (lambda ()
             (and vowls--opened
                  (not (memq first vowls--opened))
                  (vowls-server-ready-p (car vowls--servers))))
           4)
          (goto-char (point-max))
          (insert "world\n")
          (vowls-eldoc-hover (lambda (doc &rest _) (setq hover-out doc)))
          (vowls-tests--wait-until (lambda () hover-out) 2)
          (setq kill-res
                (list (equal (vowls-tests--server-text (car vowls--servers))
                             "hello\nworld\n")
                      hover-out)))))
    ;; 2. Narrow-to-region during edit, completion, inlay hints, and semantic tokens.
    (vowls-tests--with-buffer
        (list (vowls-tests--contact
               :completion [(:label "middle_done")]
               :semantic_tokens [1 0 6 0 0]))
        "header\nmiddle\nfooter\n"
      (let ((srv (car vowls--servers))
            (vowls-semantic-tokens t)
            (vowls-inlay-hints t))
        (narrow-to-region 8 15)
        (goto-char (point-max))
        (backward-char 1)
        (let* ((this-command 'completion-at-point)
               (vowls-completion-wait 2)
               (capf (vowls-completion-at-point))
               (cand (car (all-completions "middle" (nth 2 capf)))))
          (funcall (plist-get (nthcdr 3 capf) :exit-function) cand 'finished))
        (vowls--inlay-paint [(:position (:line 1 :character 0) :label ":hint" :kind 1)]
                            srv (point-min) (point-max))
        (vowls--semantic-request)
        (vowls-tests--wait-until (lambda () vowls--semantic) 2)
        (let ((narrowed-text (buffer-string))
              (is-narrowed (buffer-narrowed-p))
              (hint-count (cl-count-if (lambda (ov) (overlay-get ov 'vowls-inlay-hint))
                                       (overlays-in (point-min) (point-max)))))
          (widen)
          (setq narrow-res
                (list is-narrowed
                      narrowed-text
                      hint-count
                      (equal (vowls-tests--server-text srv)
                             "header\nmiddle_done\nfooter\n"))))))
    ;; 3. Disable vowls-mode, perform large multi-line edits while off, re-enable via vowls-ensure.
    (vowls-tests--with-buffer (list (vowls-tests--contact)) "line1\nline2\n"
      (vowls-mode -1)
      (erase-buffer)
      (dotimes (i 25)
        (insert (format "rewritten-%02d あ😀\n" i)))
      (vowls-ensure)
      (vowls-tests--wait-until (lambda () vowls--opened) 3)
      (let ((srv (car vowls--servers)))
        (goto-char (point-min))
        (insert "TOP\n")
        (setq toggle-res
              (equal (vowls-tests--server-text srv)
                     (buffer-substring-no-properties (point-min) (point-max))))))
    (list kill-res narrow-res toggle-res)))

(cort-deftest vowls/batch6-pbt-and-scenarios
  '((:equal (vowls-tests--pbt-run 20261222 240)
            '(240 t))
    (:equal (vowls-tests--sigkill-narrowing-and-retoggle)
            '((t "recovered hover")
              (t "middle_done\n" 1 t)
              t))))

;;; Status, exits, timeouts and contacts

(defun vowls-tests--log-buffer-count (directory)
  "Return the number of log buffers of servers for the project DIRECTORY."
  (let ((name (regexp-quote (file-name-nondirectory (directory-file-name directory)))))
    (cl-count-if (lambda (buffer)
                   (string-match-p (format "\\` ?\\*vowls: .*%s.* \\(stderr\\|events\\)\\*\\'" name)
                                   (buffer-name buffer)))
                 (buffer-list))))

(defun vowls-tests--status ()
  "Return what the status buffer shows for two servers, and its stderr button."
  (vowls-tests--with-buffer
      (list (append (vowls-tests--contact :name "first" :encoding "utf-8")
                    '(:vowls-features (:hover :definition)))
            (append (vowls-tests--contact :name "second") '(:vowls-priority 2)))
      "fred\n"
    (pcase-let ((`(,second ,first) vowls--servers))
      (cl-flet ((route (feature)
                  (save-excursion
                    (goto-char (point-min))
                    (re-search-forward (format "^  %s +\\(.*\\)$" feature))
                    (match-string-no-properties 1))))
        (save-window-excursion
          (unwind-protect
              (progn
                (vowls-status)
                (let ((text (buffer-string))
                      (names (mapcar #'vowls-server-name (list second first))))
                  (list (and (string-match-p "Status +ready" text)
                             (string-match-p "Encoding +utf-8" text)
                             (string-match-p "Encoding +utf-16" text)
                             (string-match-p "Features +:hover :definition" text)
                             (string-match-p "Features +all" text)
                             t)
                        (equal (route :hover) (string-join names ", "))
                        (equal (route :formatting) (car names))
                        (route :type-definition)
                        (progn
                          (goto-char (point-min))
                          (search-forward "[stderr]")
                          (push-button (match-beginning 0))
                          (eq (current-buffer) (jsonrpc-stderr-buffer second))))))
            (when-let* ((buffer (get-buffer "*Vowls Status*")))
              (kill-buffer buffer))))))))

(defun vowls-tests--exit-buffers ()
  "Return the log buffer counts after a shutdown, a crash and a second crash.
Also return whether the status buffer lists the logs of the crash."
  (let ((vowls-autoreconnect nil))
    (vowls-tests--with-buffer (list (vowls-tests--contact)) "a\n"
      (let ((counts nil) (listed nil))
        (cl-flet ((stop (function)
                    (let ((server (car vowls--servers)))
                      (funcall function server)
                      (vowls-tests--wait-until
                       (lambda () (eq (vowls-server-status server) 'exited)) 5)
                      (accept-process-output nil 0.05)
                      (push (vowls-tests--log-buffer-count dir) counts)))
                  (start ()
                    (vowls-ensure)
                    (vowls-tests--wait-until (lambda () vowls--opened) 5)))
          (unwind-protect
              (progn
                (stop #'vowls-shutdown)
                (start)
                (stop (lambda (server) (delete-process (vowls--server-process server))))
                (let ((stderr (jsonrpc-stderr-buffer (car vowls--servers))))
                  (save-window-excursion
                    (vowls-status)
                    (setq listed (and (string-match-p "Status +exited" (buffer-string)) t))
                    (kill-buffer))
                  (start)
                  (stop (lambda (server) (delete-process (vowls--server-process server))))
                  (list (nreverse counts) listed (buffer-live-p stderr))))
            (maphash (lambda (_ buffers) (mapc #'kill-buffer (seq-filter #'buffer-live-p buffers)))
                     vowls--exited-buffers)
            (clrhash vowls--exited-buffers)))))))

(defun vowls-tests--exit-stderr ()
  "Return whether the last standard error of a server that failed is kept."
  (let ((vowls-tests--wait-for-open nil)
        (contact (list "/bin/sh" "-c" "read -r line; echo last words >&2; exit 3")))
    (vowls-tests--with-buffer (list contact) "a\n"
      (let ((server (car vowls--servers)))
        (vowls-tests--wait-until (lambda () (eq (vowls-server-status server) 'exited)) 5)
        (let ((buffer (get-buffer (format "*%s stderr*" (vowls-server-name server)))))
          (unwind-protect
              (with-current-buffer buffer
                (vowls-tests--wait-until
                 (lambda () (equal (buffer-string) "last words\n")) 2))
            (kill-buffer buffer)))))))

(defun vowls-tests--initialize-timeout ()
  "Return the state of a server that does not answer initialize in time."
  (let ((vowls-tests--wait-for-open nil)
        (vowls-initialize-timeout 0.3))
    (vowls-tests--with-buffer (list (vowls-tests--contact :hold ["initialize"])) "a\n"
      (let* ((server (car vowls--servers))
             (request (vow-all-settled (list (vowls-request server 'fake/log nil)))))
        (vowls-tests--wait-until (lambda () (eq (vowls-server-status server) 'exited)) 5)
        (list (process-live-p (vowls--server-process server))
              (car (plist-get (car (vowls-tests--wait request)) :reason)))))))

(cort-deftest vowls/server-lifecycle
  '((:equal (vowls-tests--exit-buffers) '((0 2 2) t nil))
    (:eq (vowls-tests--exit-stderr) t)
    (:equal (vowls-tests--initialize-timeout) '(nil vowls-server-exited))))

(defun vowls-tests--partial-definition (fast-locations)
  "Ask two servers for a definition, one of which does not answer.
The other answers with FAST-LOCATIONS.  Return the number of xrefs, or
the error, and the number of requests cancelled in the slow server."
  (vowls-tests--with-buffer
      (list (vowls-tests--contact :name "slow" :hold ["textDocument/definition"])
            (vowls-tests--contact :name "fast" :references fast-locations))
      "fred\n"
    (let* ((slow (car vowls--servers))
           (vowls-xref-wait 0.5)
           (vowls-merge-timeout 1)
           (shown 'nothing))
      (cl-letf (((symbol-function 'xref-show-xrefs) (lambda (&rest _) (setq shown 'xrefs))))
        (let ((result (condition-case nil
                          (length (xref-backend-definitions
                                   'vowls (xref-backend-identifier-at-point 'vowls)))
                        (user-error 'still-searching))))
          (vowls-tests--wait-until
           (lambda () (not (seq-empty-p (plist-get (vowls-tests--log slow) :cancelled)))) 5)
          (vowls-tests--wait (vow-delay 0.05))
          (list result shown (length (plist-get (vowls-tests--log slow) :cancelled))))))))

(defun vowls-tests--code-action-timeout ()
  "Return the text after a quick fix while another server does not answer."
  (vowls-tests--with-buffer
      (list (vowls-tests--contact :name "slow" :hold ["textDocument/codeAction"])
            (vowls-tests--contact :name "fast" :quickfixes [(:title "fixed")]))
      "fred x\n"
    (let ((vowls-merge-timeout 0.3))
      (save-window-excursion
        (switch-to-buffer (current-buffer))
        (vowls-code-action-quickfix (point) (point))
        (vowls-tests--wait-until (lambda () (string-prefix-p "fixed" (buffer-string))) 5)
        (buffer-string)))))

(cort-deftest vowls/slow-server
  '((:equal (vowls-tests--partial-definition (vector (vowls-tests--location 0))) '(1 nothing 1))
    ;; Without a definition in hand, the search goes on until the timeout.
    (:equal (vowls-tests--partial-definition []) '(still-searching nothing 1))
    (:equal (vowls-tests--code-action-timeout) "fixed x\n")))

(ert-deftest vowls-test-invalid-contacts ()
  (dolist (contact '(("localhost" 0) ("localhost" 65536) ("server" "--port" :autoport)))
    (should-error (vowls-server-start (cons 'transient default-directory) contact)
                  :type 'user-error)))

(defun vowls-tests--navigation ()
  "Exercise document features on the first attached provider."
  (let* ((server (car vowls--servers))
         (init (vowls-tests--wait (vowls-request server 'fake/initialize nil)))
         (caps (plist-get (plist-get init :capabilities) :textDocument))
         opened shown)
    (dolist (key '(:diagnostic :inlayHint :callHierarchy :typeHierarchy :codeLens :documentLink))
      (should (plist-member caps key)))
    (vowls-tests--wait (vowls--pull-diagnostics server))
    (vowls-tests--wait (vowls--pull-diagnostics server))
    (should (equal (alist-get server vowls--pull-result-ids) "pull-r1"))
    (should (equal (plist-get (car (alist-get server vowls--diagnostics)) :message) "problem"))
    (should (equal (aref (plist-get (vowls-tests--log server) :diag_requests) 1) "pull-r1"))
    (vowls-tests--wait (vowls--inlay-request-server server (list (cons 1 (point-max)))))
    (let* ((hint (seq-find (lambda (ov) (overlay-get ov 'vowls-inlay-hint))
                           (overlays-in 1 (point-max))))
           (text (overlay-get hint 'after-string)))
      (should (equal text ": int"))
      (should (equal (get-text-property 0 'help-echo text) "Type info")))
    (cl-letf (((symbol-function 'xref-show-xrefs)
               (lambda (fetcher &rest _) (push (funcall fetcher) shown)))
              ((symbol-function 'completing-read)
               (lambda (_prompt choices &rest _) (caar choices)))
              ((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
              ((symbol-function 'browse-url) (lambda (uri &rest _) (setq opened uri))))
      (dolist (command '(vowls-incoming-calls vowls-outgoing-calls vowls-supertypes vowls-subtypes))
        (vowls-tests--wait (funcall command)))
      (should (= (length shown) 4))
      (dolist (items shown)
        (should (equal (xref-file-location-file (xref-item-location (car items))) buffer-file-name)))
      (vowls-tests--wait (vowls-code-lens))
      (vowls-tests--wait (vowls-document-link))
      (should (equal opened "https://example.invalid/")))
    (let ((log (vowls-tests--log server)))
      (should (equal (plist-get log :commands) [(:command "fake.arguments" :arguments [42])]))
      (dolist (method '("callHierarchy/incomingCalls" "callHierarchy/outgoingCalls"
                        "typeHierarchy/supertypes" "typeHierarchy/subtypes"
                        "codeLens/resolve" "documentLink/resolve"))
        (should (seq-contains-p (plist-get log :methods) method #'equal))))))

(defun vowls-tests--navigation-contact (&optional tcp)
  "Return the mock command for document features, optionally over TCP."
  (vowls-tests--contact
   :navigation t :tcp (or tcp :json-false)
   :inlay_label [(:value ": ") (:value "int")]
   :pull_diagnostics (vector (list :range (vowls-tests--range 0 0 3)
                                   :message "problem" :severity 1))))

(ert-deftest vowls-test-navigation-stdio ()
  (vowls-tests--with-buffer (list (vowls-tests--navigation-contact)) "abc\n"
    (vowls-tests--navigation)))

(ert-deftest vowls-test-navigation-routing ()
  (vowls-tests--with-buffer
      (list (vowls-tests--contact :navigation t :name "first")
            (vowls-tests--contact :navigation t :name "second"))
      "abc\n"
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_ choices &rest _)
                 (should-not (bound-and-true-p vow--draining))
                 (should (= (length choices) 2))
                 (caadr choices)))
              ((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
      (vowls-tests--wait (vowls-code-lens)))
    (let ((first (vowls-tests--log (car vowls--servers)))
          (second (vowls-tests--log (cadr vowls--servers))))
      (should-not (seq-contains-p (plist-get first :methods) "codeLens/resolve" #'equal))
      (should (seq-contains-p (plist-get second :methods) "codeLens/resolve" #'equal))
      (should (seq-empty-p (plist-get second :commands))))))

(ert-deftest vowls-test-tcp-refused ()
  (let* ((listener (make-network-process :name "vowls-port" :server t
                                         :host "127.0.0.1" :service t :noquery t))
         (port (process-contact listener :service))
         (project (cons 'transient default-directory))
         (vowls-autoreconnect nil))
    (delete-process listener)
    (let* ((server (vowls-server-start project (list "127.0.0.1" port)))
           (request (vowls-request server 'fake/log nil)))
      (should-error (vowls-tests--wait request 3) :type 'vowls-server-exited)
      (should (eq (vowls-server-status server) 'exited))
      (should-not (memq server (vowls-servers))))))

(ert-deftest vowls-test-navigation-tcp ()
  (let* ((output (generate-new-buffer " *vowls-test-port*"))
         (listener (make-process :name "vowls-test-listener" :buffer output
                                 :connection-type 'pipe :noquery t
                                 :command (vowls-tests--navigation-contact t))))
    (unwind-protect
        (let* ((port (with-current-buffer output
                       (vowls-tests--wait-until (lambda () (string-search "\n" (buffer-string))))
                       (string-to-number (buffer-string))))
               (contact (list "127.0.0.1" port :vowls-priority 7))
               (vowls-tests--wait-for-open nil))
          (vowls-tests--with-buffer (list contact) "abc\n"
            (let ((server (car vowls--servers)))
              (should (= (vowls-server-priority server) 7))
              (should (eq (process-type (vowls--server-process server)) 'network))
              (should (eq server (vowls-server-start (vowls-server-project server) contact)))
              (vowls-tests--wait (vowls-request server 'fake/initialize nil))
              (vowls-tests--navigation)
              (vowls-server-shutdown server)
              (vowls-tests--wait-until (lambda () (eq (vowls-server-status server) 'exited)))
              (should-not (memq server (vowls-servers))))))
      (delete-process listener)
      (kill-buffer output))))

(defun vowls-tests--server-events ()
  "Return the names the public and the internal hook see for some events."
  (let* ((public nil) (internal nil)
         (see-public (lambda (_server name _params) (cl-pushnew name public)))
         (see-internal (lambda (_server name _params) (cl-pushnew name internal)))
         (vowls-autoreconnect nil))
    (add-hook 'vowls-server-notification-functions see-public)
    (add-hook 'vowls--server-event-functions see-internal)
    (unwind-protect
        (vowls-tests--with-buffer (list (vowls-tests--contact)) "a\n"
          (let* ((server (car vowls--servers))
                 (partial nil)
                 (token (vowls-partial-result-token
                         (lambda (_server value) (setq partial value)))))
            (dolist (message
                     `((:id "r1" :method "client/registerCapability"
                        :params (:registrations [(:id "x" :method "none")]))
                       (:id "r2" :method "client/unregisterCapability"
                        :params (:unregisterations [(:id "x" :method "none")]))
                       (:id "r3" :method "workspace/inlayHint/refresh")
                       (:method "$/progress" :params (:token ,token :value [1]))
                       (:method "custom/event" :params (:a 1))))
              (vowls-tests--wait (vowls-request server 'fake/request message)))
            (vowls-tests--wait-until (lambda () (memq 'custom/event public)) 5)
            (vowls-forget-partial-result-token token)
            (delete-process (vowls--server-process server))
            (vowls-tests--wait-until (lambda () (memq 'vowls/exited internal)) 5)
            (list (sort public #'string<) (sort internal #'string<)
                  partial (vowls-server-progress server))))
      (remove-hook 'vowls-server-notification-functions see-public)
      (remove-hook 'vowls--server-event-functions see-internal))))

(defun vowls-tests--log-messages ()
  "Return the shown messages and whether a log message is in the stderr buffer."
  (vowls-tests--with-buffer (list (vowls-tests--contact)) "a\n"
    (let ((server (car vowls--servers)) (shown nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args) (push (apply #'format format args) shown))))
        (dolist (type '(4 5 3))
          (vowls-tests--wait
           (vowls-request server 'fake/request
                          (list :method "window/showMessage"
                                :params (list :type type :message (format "text %d" type))))))
        (vowls-tests--wait-until (lambda () (cl-some (lambda (m) (string-search "text 3" m)) shown))
                                 5))
      (list (length (seq-filter (lambda (m) (string-search "text" m)) shown))
            (with-current-buffer (jsonrpc-stderr-buffer server) (buffer-string))))))

(cort-deftest vowls/server-events
  '((:equal (vowls-tests--server-events)
            '(($/progress custom/event)
              (vowls/exited vowls/register vowls/unregister workspace/inlayHint/refresh)
              [1] nil))
    (:equal (vowls-tests--log-messages) '(1 "text 4\ntext 5\n"))))

(defun vowls-tests--flymake-mode ()
  "Return `flymake-mode' after `vowls-mode', when it was off and on before."
  (vowls-tests--with-buffer (list (vowls-tests--contact)) "a\n"
    (let ((during flymake-mode))
      (vowls-mode -1)
      (let ((off flymake-mode))
        (flymake-mode 1)
        (vowls-ensure)
        (vowls-tests--wait-until (lambda () vowls--opened) 5)
        (vowls-mode -1)
        (prog1 (list during off flymake-mode)
          (flymake-mode -1))))))

(defun vowls-tests--flymake-advice ()
  "Return whether Flymake is advised for a local, a remote and no file."
  (cl-flet ((advised () (and (advice-member-p #'vowls--flymake-run-backend 'flymake--run-backend)
                             t)))
    (vowls-diagnostics-unload-function)
    (unwind-protect
        (list (progn (vowls-tests--with-buffer (list (vowls-tests--contact)) "a\n" t) (advised))
              (progn (ignore (vowls-tests--remotely
                              (vowls-tests--with-buffer (list (vowls-tests--contact)) "a\n" t)))
                     (advised))
              (progn (vowls-diagnostics-unload-function) (advised))
              (memq #'vowls--diagnostics-event vowls--server-event-functions))
      (add-hook 'vowls-server-notification-functions #'vowls--diagnostics-notification)
      (add-hook 'vowls--server-event-functions #'vowls--diagnostics-event))))

(defun vowls-tests--display-unload ()
  "Return the display functions on the global hooks before and after unloading."
  (cl-flet ((hooked ()
              (list (and (memq #'vowls--display-notification
                               vowls-server-notification-functions)
                         t)
                    (and (memq #'vowls--display-event vowls--server-event-functions) t)
                    (and (memq #'vowls--watch-event vowls--server-event-functions) t))))
    (let ((vowls-server-notification-functions
           (copy-sequence vowls-server-notification-functions))
          (vowls--server-event-functions (copy-sequence vowls--server-event-functions)))
      (list (hooked) (vowls-display-unload-function) (hooked)))))

(cort-deftest vowls/display-unload
  '((:equal (vowls-tests--display-unload) '((t t t) nil (nil nil nil)))))

(cort-deftest vowls/flymake-mode
  '((:equal (vowls-tests--flymake-mode) '(t nil t))
    (:equal (vowls-tests--flymake-advice) '(nil t nil nil))))

(defun vowls-tests--tty-queue ()
  "Return the output of a process on a tty that gets input before it is ready.
Check that starting it and sending to it does not wait."
  (let* ((default-directory (concat "/vowlstty::" temporary-file-directory))
         (tramp-verbose 1)
         (output "")
         (process (vowls--make-process
                   :name "vowls-tty-queue" :buffer nil :connection-type 'pipe
                   :coding 'no-conversion
                   :command (list "/bin/sh" "-c" "while IFS= read -r l; do echo \"<$l>\"; done")
                   :filter (lambda (_ string) (setq output (concat output string)))))
         (pending (process-get process 'vowls-tty-pending)))
    (unwind-protect
        (progn
          (dolist (line '("one\n" "two\n" "three\n"))
            (vowls--process-send process line))
          (let ((queued (length (process-get process 'vowls-tty-queue))))
            (vowls-tests--wait-until (lambda () (string-search "<three>" output)) 10)
            (vowls--process-send process "four\n")
            (vowls-tests--wait-until (lambda () (string-search "<four>" output)) 10)
            (list pending queued (process-get process 'vowls-tty-pending)
                  (split-string output "[\r\n]+" t))))
      (delete-process process))))

(defun vowls-tests--remote-eof ()
  "Return the output of commands that read their input to its end.
The login shell of the direct test method may complain first."
  (let ((directory (concat vowls-tests--remote temporary-file-directory)))
    (mapcar (lambda (input)
              (let ((output (vowls-tests--wait
                             (vowls--remote-run directory "printf '<'; cat; printf '>'" input t))))
                (substring output (string-search "<" output))))
            '("あ\nb" ""))))

(defun vowls-tests--tty-timer (stop)
  "Return the state of the tty timer before and after a process ends early.
The process never reports a ready tty.  Call STOP with it to end it."
  (let* ((process (make-process :name "vowls-tty-timer" :buffer nil :noquery t
                                :connection-type 'pipe :command '("cat")))
         (timer (progn (vowls--await-tty process)
                       (process-get process 'vowls-tty-timer)))
         (before (and (memq timer timer-list) t)))
    (unwind-protect
        (progn
          (funcall stop process)
          (vowls-tests--wait-until (lambda () (not (memq timer timer-list))) 5)
          (list before (process-live-p process) (and (memq timer timer-list) t)
                (process-get process 'vowls-tty-timer)))
      (delete-process process)
      (cancel-timer timer))))

(defun vowls-tests--tty-default-filter (filter)
  "Return the buffer text of a process whose filter before the tty was FILTER."
  (with-temp-buffer
    (let ((process (make-process :name "vowls-tty-filter" :buffer (current-buffer)
                                 :noquery t :connection-type 'pipe :command '("cat"))))
      (unwind-protect
          (progn
            (vowls--await-tty process)
            (process-put process 'vowls-tty-filter filter)
            (vowls--tty-filter process "noise")
            (vowls--tty-filter process "\6text")
            (list (buffer-string) (process-get process 'vowls-tty-pending)))
        (set-process-sentinel process #'ignore)
        (delete-process process)))))

(cort-deftest vowls/remote-tty
  '((:equal (vowls-tests--tty-queue) '(t 3 nil ("<one>" "<two>" "<three>" "<four>")))
    (:equal (vowls-tests--tty-timer #'process-send-eof) '(t nil nil nil))
    (:equal (vowls-tests--tty-timer #'delete-process) '(t nil nil nil))
    (:equal (vowls-tests--tty-timer #'vowls--stop-watch-process) '(t nil nil nil))
    (:equal (mapcar #'vowls-tests--tty-default-filter
                    (list nil t #'internal-default-process-filter))
            '(("text" nil) ("text" nil) ("text" nil)))
    (:equal (vowls-tests--remotely (vowls-tests--remote-eof))
            (vowls-tests--both '("<あ\nb>" "<>")))))

(cort-deftest vowls/status
  '((:equal (vowls-tests--status) '(t t t "none" t))))

;;; Non-file URIs

(defvar vowls-tests--archive nil
  "Alist of (URI . TEXT) of the members `vowls-tests--archive-handler' opens.")

(defvar vowls-tests--archive-reads 0
  "Number of reads through `vowls-tests--archive-handler'.")

(defconst vowls-tests--archive-regexp
  "\\`\\(?:jar:file\\|zipfile\\)://\\(/.*\\.jar\\)\\(?:!\\|::\\)/?\\(.*\\)\\'")

(defun vowls-tests--archive-handler (op &rest args)
  "Handle the file operation OP with ARGS the way jarchive 0.12.0 does.
Reading a member makes the buffer visit it and renames the buffer, even
when the caller did not ask to visit the file."
  (let* ((uri (car args))
         (inhibit-file-name-handlers
          (cons #'vowls-tests--archive-handler
                (and (eq inhibit-file-name-operation op) inhibit-file-name-handlers)))
         (inhibit-file-name-operation op))
    (if (not (and (stringp uri) (string-match vowls-tests--archive-regexp uri)))
        (apply op args)
      (let ((jar (match-string 1 uri))
            (member (match-string 2 uri)))
        (pcase op
          ((or 'expand-file-name 'file-truename 'abbreviate-file-name) uri)
          ('file-name-directory (file-name-directory jar))
          ('file-name-nondirectory (file-name-nondirectory member))
          ((or 'file-readable-p 'file-exists-p) t)
          ((or 'file-writable-p 'file-directory-p 'file-attributes 'file-remote-p
               'file-symlink-p 'vc-registered 'make-auto-save-file-name)
           nil)
          ('get-file-buffer
           (seq-find (lambda (b) (equal uri (buffer-local-value 'buffer-file-name b)))
                     (buffer-list)))
          ('insert-file-contents
           (cl-incf vowls-tests--archive-reads)
           (setq buffer-file-name uri)
           (insert (or (cdr (assoc uri vowls-tests--archive))
                       (error "No member %s" member)))
           (goto-char (point-min))
           (unless (nth 1 args) (set-buffer-modified-p nil))
           (rename-buffer (format "%s(%s)" (file-name-nondirectory member)
                                  (file-name-nondirectory jar))
                          t)
           (list uri (buffer-size)))
          (_ (apply op args)))))))

(defmacro vowls-tests--with-archive (members &rest body)
  "Run BODY with a file name handler that opens MEMBERS, an alist of (URI . TEXT)."
  (declare (indent 1))
  `(let ((vowls-tests--archive ,members)
         (vowls-tests--archive-reads 0)
         (vowls--uri-projects (make-hash-table :test #'equal))
         (file-name-handler-alist
          (cons (cons vowls-tests--archive-regexp #'vowls-tests--archive-handler)
                file-name-handler-alist)))
     ,@body))

(defun vowls-tests--uri-location (uri line start end)
  "Return the location of the characters START to END of LINE of URI."
  (list :uri uri :range (list :start (list :line line :character start)
                              :end (list :line line :character end))))

(defun vowls-tests--uri-conversion ()
  "Convert URIs to file names and back, with and without a handler."
  (let ((uris '("zipfile:///tmp/a%20b.jar::cljs/core.cljc"
                "jar:file:///tmp/a.jar!/cljs/core.cljc"
                "jdt://contents/java.base/java.lang/String.class?=x"
                "untitled:Untitled-1"))
        (default-directory "/tmp/"))
    (list
     (cl-every (lambda (uri)
                 (and (equal (vowls-uri-to-path uri) uri)
                      (equal (vowls-path-to-uri uri) uri)
                      (equal (vowls--normalize-file uri) uri)))
               uris)
     (mapcar #'vowls--uri-openable-p uris)
     (vowls-tests--with-archive nil (mapcar #'vowls--uri-openable-p uris))
     ;; Handlers of suffixes do not open URIs.
     (progn (auto-compression-mode 1)
            (vowls--uri-openable-p "zipfile:///tmp/a.jar::b.el.gz"))
     (mapcar #'vowls-uri-to-path
             '("file:///tmp/a%20b.txt" "FILE://localhost/tmp/a" "file://host/tmp/a"
               "/tmp/a" "c:/tmp/a" "" nil))
     (mapcar #'vowls-path-to-uri '("/tmp/a b.txt" "/vowlstty::/tmp/a" "rel.txt"))
     (mapcar (lambda (file) (and (vowls--uri-p file) t))
             '("/tmp/zipfile://a" "c:/tmp/a" "/ssh:host:/a" "zipfile:///a")))))

(defun vowls-tests--uri-xref ()
  "Jump to an archive member through a file name handler and work there."
  (let* ((uri "zipfile:///nowhere/lib.jar::pkg/core.txt")
         (loc (vowls-tests--uri-location uri 1 9 11))
         (vowls-workspace-configuration nil)
         member-buffer)
    (vowls-tests--with-archive (list (cons uri "header\n(defn あ😀 [])\n"))
      (unwind-protect
          (vowls-tests--with-buffer
              (list (vowls-tests--contact :references (vector loc loc)))
              "foo\n"
            (let* ((server (car vowls--servers))
                   (source (current-buffer))
                   (before (mapcar #'buffer-name (buffer-list)))
                   (item (car (xref-backend-definitions
                               'vowls (xref-backend-identifier-at-point 'vowls))))
                   (references (xref-backend-references
                                'vowls (xref-backend-identifier-at-point 'vowls)))
                   (location (xref-item-location item))
                   (leaked (cl-set-difference
                            (mapcar #'buffer-name (buffer-list)) before :test #'equal))
                   (reads vowls-tests--archive-reads)
                   (servers (length (vowls-servers)))
                   (text-mode-hook '(vowls-ensure))
                   (marker (xref-location-marker location)))
              (setq member-buffer (marker-buffer marker))
              (list
               (list (substring-no-properties (xref-item-summary item))
                     (length references)
                     (equal (xref-location-group location) uri)
                     (xref-location-line location)
                     (xref-file-location-column location)
                     leaked reads)
               ;; The member joined the server of the source buffer.
               (with-current-buffer member-buffer
                 (vowls-tests--wait-until (lambda () vowls--opened))
                 (list (equal buffer-file-name uri)
                       buffer-read-only
                       (line-number-at-pos marker)
                       (equal vowls--servers (list server))
                       (= servers (length (vowls-servers)))
                       (equal (plist-get (vowls-text-document) :uri) uri)
                       (equal (vowls-tests--server-text server) (buffer-string))
                       (progn (vowls-ensure) (equal vowls--servers (list server)))))
               ;; Later answers use the open buffer.
               (progn
                 (setq vowls-tests--archive-reads 0)
                 (list (length (vowls-tests--wait
                                (vowls--xrefs-soon (list (list server loc)) "foo")))
                       vowls-tests--archive-reads
                       (eq (vowls--file-buffer uri) member-buffer)))
               ;; Settings come from the project, not from the archive.
               (list (eq (vowls--server-primary-buffer server) source)
                     (let (directories)
                       (cl-letf (((symbol-function 'vowls--dir-local-configuration)
                                  (lambda (_ directory _) (push directory directories) 'none)))
                         (vowls--workspace-configuration server uri))
                       (equal directories (list (file-name-as-directory dir)))))
               (vowls--watch-rule server dir
                                  (list :globPattern (list :baseUri uri :pattern "*")))
               (progn
                 (vowls--diagnostics-notification
                  server 'textDocument/publishDiagnostics
                  (list :uri uri
                        :diagnostics
                        (vector (list :range (plist-get loc :range) :message "bad"))))
                 (vowls--process-pending-diagnostics)
                 (with-current-buffer member-buffer
                   (length (alist-get server vowls--diagnostics))))
               (vowls--workspace-symbol-label (list :name "core" :location loc) server)
               ;; Edits of an open or closed member change nothing.
               (let ((buffers (length (buffer-list)))
                     (inhibit-message t))
                 (list
                  (mapcar
                   (lambda (target)
                     (vowls-apply-workspace-edit
                      (list :documentChanges
                            (vector
                             (list :textDocument (list :uri (vowls-path-to-uri file))
                                   :edits (vector (vowls-tests--edit '(0 . 0) '(0 . 3) "bar")))
                             (list :textDocument (list :uri target)
                                   :edits (vector (vowls-tests--edit '(0 . 0) '(0 . 1) "x")))))
                      server nil))
                   (list uri "zipfile:///nowhere/lib.jar::closed.txt"))
                  (buffer-string)
                  (- (length (buffer-list)) buffers))))))
        (when (buffer-live-p member-buffer) (kill-buffer member-buffer))))))

(defun vowls-tests--uri-remote ()
  "Look up a member for a remote server; the handler opens it on this host."
  (let* ((uri "zipfile:///nowhere/lib.jar::pkg/core.txt")
         (loc (vowls-tests--uri-location uri 1 0 4))
         (count 0)
         (counter (lambda (&rest _) (cl-incf count)))
         member-buffer)
    (vowls-tests--with-archive (list (cons uri "header\nbody\n"))
      (unwind-protect
          (vowls-tests--with-buffer (list (vowls-tests--contact)) "foo\n"
            (let ((server (car vowls--servers))
                  (servers (length (vowls-servers)))
                  xrefs)
              (advice-add 'tramp-send-command :before counter)
              (unwind-protect
                  (setq xrefs (vowls-tests--wait
                               (vowls--xrefs-soon (list (list server loc)) "foo")))
                (advice-remove 'tramp-send-command counter))
              (setq member-buffer
                    (marker-buffer (xref-location-marker (xref-item-location (car xrefs)))))
              (with-current-buffer member-buffer
                (text-mode)
                (vowls-ensure)
                (vowls-tests--wait-until (lambda () vowls--opened))
                (list count
                      (substring-no-properties (xref-item-summary (car xrefs)))
                      (equal vowls--servers (list server))
                      (= servers (length (vowls-servers)))
                      (equal (vowls-tests--server-text server) (buffer-string))))))
        (when (buffer-live-p member-buffer) (kill-buffer member-buffer))))))

(defun vowls-tests--uri-unreadable ()
  "Return the lines and leaked buffers of locations whose reads fail."
  (vowls-tests--with-archive nil
    (vowls-tests--with-buffer (list (vowls-tests--contact)) "foo\n"
      (let* ((server (car vowls--servers))
             (uri "jar:file:///nowhere/lib.jar!/gone.txt")
             (before (buffer-list))
             (xrefs (vowls-tests--wait
                     (vowls--xrefs-soon
                      (list (list server
                                  (vowls-tests--uri-location uri 2 0 1)
                                  (vowls-tests--uri-location uri 5 0 1)))
                      "foo"))))
        (list (mapcar (lambda (x) (xref-location-line (xref-item-location x))) xrefs)
              vowls-tests--archive-reads
              (cl-set-difference (buffer-list) before))))))

(defun vowls-tests--uri-without-handler ()
  "Look up and visit non-file URIs that no file name handler opens."
  (let* ((uri "zipfile:///nowhere/lib.jar::pkg/core.txt")
         (loc (vowls-tests--uri-location uri 1 0 1))
         (vowls--uri-projects (make-hash-table :test #'equal))
         (messages nil))
    (vowls-tests--with-buffer
        (list (vowls-tests--contact :references (vector loc)))
        "foo\n"
      (let* ((server (car vowls--servers))
             (before (buffer-list))
             (servers (length (vowls-servers)))
             (local (vowls-tests--uri-location (vowls-path-to-uri file) 0 0 3)))
        (cl-letf (((symbol-function 'message)
                   (lambda (format &rest args) (push (apply #'format format args) messages))))
          (list
           (xref-backend-definitions 'vowls (xref-backend-identifier-at-point 'vowls))
           (length messages)
           ;; The other locations of an answer stay.
           (mapcar (lambda (xref)
                     (equal (xref-location-group (xref-item-location xref)) file))
                   (vowls-tests--wait
                    (vowls--xrefs-soon (list (list server loc local loc)) "foo")))
           (length messages)
           (vowls-apply-workspace-edit
            (list :changes (list (intern (concat ":" uri))
                                 (vector (vowls-tests--edit '(0 . 0) '(0 . 0) "x"))))
            server nil)
           (cl-set-difference (buffer-list) before)
           (hash-table-count vowls--uri-projects)
           ;; A buffer of a URI that no server sent starts no server.
           (with-temp-buffer
             (setq buffer-file-name uri)
             (unwind-protect
                 (progn
                   (setq major-mode 'text-mode)
                   (vowls-ensure)
                   (list vowls--servers
                         (= servers (length (vowls-servers)))
                         (condition-case err (vowls-ensure t)
                           (user-error (cadr err)))))
               (setq buffer-file-name nil)))))))))

(cort-deftest vowls/non-file-uris
  '((:equal (vowls-tests--uri-conversion)
            '(t (nil nil nil nil) (0 0 nil nil) nil
              ("/tmp/a b.txt" "/tmp/a" nil nil nil nil nil)
              ("file:///tmp/a%20b.txt" "file:///tmp/a" "file:///tmp/rel.txt")
              (nil nil nil t)))
    (:equal (vowls-tests--uri-xref)
            '(("(defn あ😀 [])" 1 t 2 8 nil 2)
              (t t 2 t t t t t)
              (1 0 t)
              (t t)
              nil
              1
              "core  zipfile:///nowhere/lib.jar::pkg/core.txt:2"
              ((nil nil) "foo\n" 0)))
    (:equal (vowls-tests--remotely (vowls-tests--uri-remote))
            (vowls-tests--both '(0 "body" t t t)))
    (:equal (vowls-tests--uri-unreadable) '((3 6) 1 nil))
    (:equal (vowls-tests--uri-without-handler)
            '(nil 1 (t) 2 nil nil 0
              (nil t "[vowls] No server sent zipfile:///nowhere/lib.jar::pkg/core.txt")))))

;;; vowls-tests.el ends here
