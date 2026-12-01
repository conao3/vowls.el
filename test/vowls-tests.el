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
(require 'vowls)

(defvar vowls-tests--dir
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory of the tests.")

(defvar vowls-tests--python (or (executable-find "python3") "python3"))

(defvar vowls-tests--remote nil
  "Remote prefix of the files of the tests, or nil for local files.")

(defun vowls-tests--contact (&rest config)
  "Return the contact of a fake server with CONFIG, a plist of its settings."
  (list vowls-tests--python (expand-file-name "fake-server.py" vowls-tests--dir)
        (json-serialize (or config '(:name "fake")))))

(defun vowls-tests--wait (vow &optional seconds)
  "Return the value of VOW within SECONDS."
  (vow-wait vow (or seconds 10)))

(defun vowls-tests--wait-until (predicate &optional seconds)
  "Wait until PREDICATE returns non-nil, at most SECONDS; return its value."
  (let ((deadline (+ (float-time) (or seconds 10))) value)
    (while (and (not (setq value (funcall predicate))) (< (float-time) deadline))
      (if vow--jobs-head (vow--drain) (accept-process-output nil 0.01)))
    value))

(defmacro vowls-tests--with-buffer (contacts text &rest body)
  "Visit a file with TEXT that the servers of CONTACTS manage, and run BODY.
Point is at the start of the buffer.  The servers are shut down after."
  (declare (indent 2))
  `(let* ((dir (concat vowls-tests--remote (make-temp-file "vowls-test" t)))
          (file (expand-file-name "test.txt" dir))
          (vowls-server-programs (list (cons 'text-mode ,contacts)))
          (vowls-semantic-tokens nil)
          (vowls-inlay-hints nil)
          (buffer nil))
     (with-temp-file file (insert ,text))
     (unwind-protect
         (progn
           (setq buffer (find-file-noselect file))
           (with-current-buffer buffer
             (text-mode)
             (vowls-ensure)
             (vowls-tests--wait-until (lambda () (cl-every #'vowls-server-ready-p vowls--servers)))
             (vowls-tests--wait-until (lambda () (= (length vowls--opened) (length vowls--servers))))
             (goto-char (point-min))
             ,@body))
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (let ((servers vowls--servers))
             (set-buffer-modified-p nil)
             (kill-buffer buffer)
             (dolist (s servers)
               (ignore-errors (delete-process (jsonrpc--process s)))))))
       (delete-directory dir t))))

(defun vowls-tests--server-text (server)
  "Return the text of the current buffer as SERVER sees it."
  (vowls-send-changes)
  (vowls-tests--wait (vowls-request server 'fake/text (list :uri (plist-get (vowls-text-document) :uri)))))

(defun vowls-tests--log (server)
  "Return the log of SERVER: (:methods METHODS :cancelled IDS)."
  (vowls-tests--wait (vowls-request server 'fake/log nil)))

(defun vowls-tests--sync (encoding)
  "Edit a buffer with wide characters and return whether a server with ENCODING agrees."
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
      (list (cl-notany (lambda (c) (eq (cadr c) 'full)) vowls--pending-changes)
            (memq #'vowls--before-change before-change-functions)
            (equal (vowls-tests--server-text server) (buffer-string))))))

(cort-deftest vowls/sync-far
  '((:equal (mapcar (lambda (x) (and x t)) (vowls-tests--sync-far)) '(t t t))))

(cort-deftest vowls/sync
  '((:eq (vowls-tests--sync "utf-16") t)
    (:eq (vowls-tests--sync "utf-8") t)
    (:eq (vowls-tests--sync "utf-32") t)))

(defun vowls-tests--cancel ()
  "Cancel a slow request; return its rejection and whether the server saw the cancel."
  (vowls-tests--with-buffer (list (vowls-tests--contact :delays '(:textDocument/hover 1.0)))
      "hello\n"
    (let* ((server (car vowls--servers))
           (token (vowls-token-create))
           (vow (vowls-request server :textDocument/hover (vowls-position-params server) :token token))
           (reason nil))
      (vowls-token-cancel token)
      (condition-case err (vowls-tests--wait vow) (vowls-cancelled (setq reason (car err))))
      (list reason (and (plist-get (vowls-tests--log server) :cancelled) t)))))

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
  '((:equal (vowls-tests--cancel) '(vowls-cancelled t))
    (:eq (vowls-tests--timeout) 'vowls-timeout)))

(defun vowls-tests--item (label &optional sort)
  "Return a completion item with LABEL and SORT text."
  (list :label label :sortText (or sort label)))

(defun vowls-tests--complete (configs input)
  "Complete INPUT with servers of CONFIGS; return (ELAPSED-FIRST CANDIDATES REQUESTS).
ELAPSED-FIRST is how long the first capf call took, CANDIDATES the
candidates once the answers arrived, and REQUESTS the number of
completion requests each server received after typing one more
character."
  (vowls-tests--with-buffer (mapcar (lambda (c) (apply #'vowls-tests--contact c)) configs)
      ""
    (insert input)
    (let* ((t0 (float-time))
           (capf (vowls-completion-at-point))
           (elapsed (- (float-time) t0)))
      (vowls-tests--wait-until
       (lambda () (= (length (vowls--session-answers vowls--completion-session))
                     (length vowls--servers))))
      (let ((candidates (all-completions "" (nth 2 capf))))
        (insert "e")
        (vowls-completion-at-point)
        ;; An incomplete answer is asked again once typing pauses.
        (vowls-tests--wait-until (lambda () nil) (* 3 vowls-completion-requery-delay))
        (vowls-tests--wait-until (lambda () (null (vowls--session-inflight vowls--completion-session))))
        (list elapsed
              (mapcar #'substring-no-properties candidates)
              (mapcar (lambda (s) (cl-count "textDocument/completion"
                                            (plist-get (vowls-tests--log s) :methods)
                                            :test #'equal))
                      vowls--servers))))))

(defun vowls-tests--complete-fast ()
  "Return non-nil if the first capf call returned without waiting for a slow server."
  (< (car (vowls-tests--complete
           (list (list :delays '(:textDocument/completion 0.5)
                       :completion (vector (vowls-tests--item "fred"))))
           "fr"))
     0.1))

(cort-deftest vowls/completion
  '((:eq (vowls-tests--complete-fast) t)
    ;; Two servers: candidates of both, sorted by score then sortText.
    (:equal (nth 1 (vowls-tests--complete
                    (list (list :completion (vector (vowls-tests--item "frame" "2")
                                                    (vowls-tests--item "xfr")))
                          (list :completion (vector (vowls-tests--item "fred" "1"))))
                    "fr"))
            '("fred" "frame" "xfr"))
    ;; A complete answer is filtered locally: no new request when typing on.
    (:equal (nth 2 (vowls-tests--complete
                    (list (list :completion (vector (vowls-tests--item "fred"))))
                    "fr"))
            '(1))
    ;; An incomplete answer is asked again for the longer input.
    (:equal (nth 2 (vowls-tests--complete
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
             :delays '(:textDocument/formatting 0.3)
             :formatting (vector (vowls-tests--edit '(0 . 2) '(0 . 4) " "))))
      "fn  x()\n"
    (vowls-format-buffer)
    (goto-char 4)
    (insert "Z")
    (vowls-tests--wait-until (lambda () nil) 0.6)
    (buffer-string)))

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

(defun vowls-tests--range (line)
  "Return the range of the first character of LINE."
  (list :start (list :line line :character 0) :end (list :line line :character 1)))

(cort-deftest vowls/diagnostics
  '((:equal (vowls-tests--diagnostics) '(1 2))
    (:eql (vowls-tests--untrusted-diagnostics) 1)))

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
  "Save with `vowls-format-on-save'; when LATE, edit after the formatting was computed.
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
                                   (list (vowls--glob-regexp "**/*.txt")))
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

(cort-deftest vowls/hints
  '((:eql (vowls-tests--dropped-hints) 1)))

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
     (mapcar (lambda (vowls-tests--remote) ,form)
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

(cort-deftest vowls/remote-io
  '((:equal (vowls-tests--remotely (vowls-tests--remote-long)) (vowls-tests--both t))
    (:equal (vowls-tests--remotely (vowls-tests--remote-unvisited))
            (vowls-tests--both '(("last あ" 5 t) ("あ fred" 2 t) ("7" 4 t))))
    (:equal (vowls-tests--remotely (vowls-tests--remote-watch)) (vowls-tests--both '(3 t)))
    (:equal (car (vowls-tests--remotely (vowls-tests--remote-commands))) 0)))

;;; vowls-tests.el ends here
