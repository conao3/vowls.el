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
  `(let* ((dir (make-temp-file "vowls-test" t))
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
    (:eq (> (vowls--fuzzy-score "Ar" "Arc") (vowls--fuzzy-score "Ar" "ArcSwap")) t)))

(defun vowls-tests--map (beg end changes)
  "Map BEG and END over CHANGES, a list of (BEG OLD NEW) from version 0."
  (with-temp-buffer
    (let ((v 0))
      (setq vowls--version (length changes)
            vowls--change-log (reverse (mapcar (lambda (c) (cons (cl-incf v) c)) changes)))
      (vowls-map-region beg end 0))))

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

(cort-deftest vowls/format
  '((:equal (vowls-tests--format "typed\n") "fn x()\nlast\ntyped\n")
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

(defun vowls-tests--range (line)
  "Return the range of the first character of LINE."
  (list :start (list :line line :character 0) :end (list :line line :character 1)))

(cort-deftest vowls/diagnostics
  '((:equal (vowls-tests--diagnostics) '(1 2))))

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

;;; vowls-tests.el ends here
