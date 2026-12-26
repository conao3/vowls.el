;;; vowls-document.el --- Document synchronization for vowls  -*- lexical-binding: t; -*-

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

;; Keeps the documents of the buffers in sync with every server
;; attached to them, converts between buffer positions and LSP
;; positions in the encoding each server chose, and keeps the document
;; version and a log of the changes since recent versions.  The log
;; lets an answer computed for an older version be applied to the
;; current text when the edits since then do not overlap it.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'vowls-server)

(declare-function vowls-mode "vowls" (&optional arg))
(declare-function vowls--diagnostics-setup "vowls-diagnostics" ())
(declare-function vowls--diagnostics-start "vowls-diagnostics" (server))
(declare-function vowls--diagnostics-teardown "vowls-diagnostics" ())

(defcustom vowls-send-changes-idle-time 0.2
  "Seconds of idle time after which changes are sent to the servers.
Changes are also sent before every request."
  :type 'number
  :group 'vowls
  :package-version '(vowls . "0.2.0"))

(defvar-local vowls--servers nil
  "Servers attached to the current buffer, in order of priority.")

(defvar-local vowls--version 0
  "Version of the document of the current buffer.")

(defvar-local vowls--language-id nil
  "LSP language identifier of the current buffer.")

(defvar-local vowls--pending-changes nil
  "Changes not sent yet, newest first.
Each element is (VERSION START-LINE START-PREFIX END-LINE END-PREFIX TEXT).
The prefixes are the text of the lines before the positions.  A start
prefix of `full' means the whole document must be sent.")

(defvar-local vowls--before-change nil
  "(BEG END START-LINE START-PREFIX END-LINE END-PREFIX) of the change in progress.")

(defvar-local vowls--last-tick nil
  "Value of `buffer-chars-modified-tick' after the latest tracked change.")

(defvar-local vowls--sent-snapshot nil
  "(VERSION . TEXT) of the last version sent before pending changes began.")

(defvar-local vowls--change-log nil
  "Changes since recent versions, newest first.
Each element is (VERSION BEG OLD-LENGTH NEW-LENGTH): the change that made
VERSION replaced OLD-LENGTH characters at BEG with NEW-LENGTH ones.")

(defvar-local vowls--change-log-length 0
  "Number of elements of `vowls--change-log'.")

(defconst vowls--change-log-limit 2000
  "Number of changes kept in `vowls--change-log'.")

(defvar-local vowls--send-timer nil)

(defvar-local vowls--opened nil
  "Servers the document of the current buffer was opened in.")

(defvar-local vowls--server-versions nil
  "Alist of (SERVER . VERSION) of the latest text sent to each server.")

(defvar vowls-mode)

(defvar vowls-document-change-functions nil
  "Abnormal hook called in the buffer with (BEG END OLD-LEN) after a change.")

(defvar vowls-document-send-functions nil
  "Abnormal hook called in the buffer after changes were sent to the servers.")


;;; Positions

(defsubst vowls--units (string encoding)
  "Return the length of STRING in the code units of ENCODING."
  (pcase encoding
    ('utf-32 (length string))
    ('utf-8 (string-bytes (encode-coding-string string 'utf-8-unix t)))
    (_ (if (= (string-bytes string) (length string))
           (length string)
         (+ (length string)
            (cl-loop for c across string count (> c #xFFFF)))))))

(defvar-local vowls--line-cache nil
  "(MARKER LINE TICK): the zero-based line of a recent position at TICK.
Counting lines from the start of the buffer at every change is slow in
long files, so the line of a change is counted from the previous one.
A change before MARKER or an unhooked tick advance invalidates the cache.")

(defun vowls--invalidate-line-cache ()
  "Release and clear `vowls--line-cache' in the current buffer."
  (when (markerp (car-safe vowls--line-cache))
    (set-marker (car vowls--line-cache) nil))
  (setq vowls--line-cache nil))

(defun vowls--count-newlines (beg end)
  "Return the number of newlines between BEG and END, BEG <= END."
  (save-excursion
    (goto-char beg)
    (let ((n 0))
      (while (search-forward "\n" end t) (setq n (1+ n)))
      n)))

(defun vowls--line-number (pos)
  "Return the zero-based line of POS in the widened buffer."
  (save-restriction
    (widen)
    (let* ((tick (buffer-chars-modified-tick))
           (cache (if (and vowls--line-cache
                           (consp (cdr vowls--line-cache))
                           (eql (nth 2 vowls--line-cache) tick))
                      vowls--line-cache
                    (vowls--invalidate-line-cache)))
           (mark (and cache (marker-position (car cache))))
           (cached (and cache (cadr cache)))
           (line (cond ((and mark (<= mark pos) (< (- pos mark) 20000))
                        (+ cached (vowls--count-newlines mark pos)))
                       ((and mark (> mark pos) (< (- mark pos) 20000))
                        (- cached (vowls--count-newlines pos mark)))
                       (t (1- (line-number-at-pos pos t))))))
      (if cache
          (progn
            (set-marker (car cache) pos)
            (setcar (cdr cache) line)
            (setcar (cddr cache) tick))
        (setq vowls--line-cache (list (copy-marker pos) line tick)))
      line)))

(defun vowls--line-prefix (pos)
  "Return (LINE . PREFIX) of POS: its zero-based line and the text before it."
  (save-excursion
    (goto-char pos)
    (cons (vowls--line-number pos)
          (buffer-substring-no-properties (line-beginning-position) pos))))

(defun vowls-pos-to-lsp (pos &optional server)
  "Return the LSP position of POS for SERVER as a plist."
  (let ((encoding (if server (vowls-server-position-encoding server) 'utf-16)))
    (save-restriction
      (widen)
      (save-excursion
        (goto-char pos)
        (let ((here (point)))
          (list :line (vowls--line-number here)
                :character (if (eq encoding 'utf-32)
                               (- here (line-beginning-position))
                             (vowls--units (buffer-substring-no-properties
                                            (line-beginning-position) here)
                                           encoding))))))))

(defun vowls--move-to-column (column encoding)
  "Move forward on the current line by COLUMN code units of ENCODING."
  (let ((eol (line-end-position)))
    (pcase encoding
      ('utf-32 (goto-char (min eol (+ (point) column))))
      ('utf-8 (goto-char (min eol (or (byte-to-position (+ (position-bytes (point)) column))
                                      eol))))
      (_ (let ((target (min eol (+ (point) (max 0 column)))))
           ;; In ASCII text a code unit is a character.
           (if (= (- (position-bytes target) (position-bytes (point))) (- target (point)))
               (goto-char target)
             (let ((left column))
               (while (and (> left 0) (< (point) eol))
                 (setq left (- left (if (> (char-after) #xFFFF) 2 1)))
                 (forward-char)))))))))

(defun vowls-lsp-to-pos (position &optional server)
  "Return the buffer position of the LSP POSITION plist for SERVER."
  (let ((encoding (if server (vowls-server-position-encoding server) 'utf-16))
        (target-line (max 0 (or (plist-get position :line) 0)))
        (target-col (max 0 (or (plist-get position :character) 0))))
    (save-restriction
      (widen)
      (save-excursion
        (let* ((tick (buffer-chars-modified-tick))
               (cache (if (and vowls--line-cache
                               (consp (cdr vowls--line-cache))
                               (eql (nth 2 vowls--line-cache) tick))
                          vowls--line-cache
                        (vowls--invalidate-line-cache)))
               (mark (and cache (marker-position (car cache))))
               (cached (and cache (cadr cache)))
               rem)
          (if (and mark (<= (abs (- target-line cached)) 1000))
              (progn
                (goto-char mark)
                (beginning-of-line)
                (setq rem (forward-line (- target-line cached))))
            (goto-char (point-min))
            (setq rem (forward-line target-line)))
          (when (and (= rem 0) (bolp))
            (if cache
                (progn
                  (set-marker (car cache) (point))
                  (setcar (cdr cache) target-line)
                  (setcar (cddr cache) tick))
              (setq vowls--line-cache (list (copy-marker (point)) target-line tick)))))
        (vowls--move-to-column target-col encoding)
        (point)))))

(defun vowls-lsp-range-to-region (range &optional server)
  "Return (BEG . END) of the LSP RANGE for SERVER."
  (cons (vowls-lsp-to-pos (plist-get range :start) server)
        (vowls-lsp-to-pos (plist-get range :end) server)))

(defun vowls-region-to-lsp-range (beg end &optional server)
  "Return the LSP range of BEG and END for SERVER."
  (list :start (vowls-pos-to-lsp beg server) :end (vowls-pos-to-lsp end server)))

(defvar-local vowls--uri-cache nil
  "(FILE . URI) of the current buffer.")

(defun vowls-text-document (&optional buffer)
  "Return the TextDocumentIdentifier of BUFFER."
  (with-current-buffer (or buffer (current-buffer))
    (let ((file (or buffer-file-name default-directory)))
      (unless (eq file (car vowls--uri-cache))
        (setq vowls--uri-cache (cons file (vowls-path-to-uri file))))
      (list :uri (cdr vowls--uri-cache)))))

(defun vowls--opened-text-document ()
  "Return the TextDocumentIdentifier of the open current buffer."
  (if vowls--uri-cache
      (list :uri (cdr vowls--uri-cache))
    (vowls-text-document)))

(defun vowls-position-params (&optional server pos)
  "Return TextDocumentPositionParams at POS for SERVER."
  (list :textDocument (vowls-text-document)
        :position (vowls-pos-to-lsp (or pos (point)) server)))


;;; Version mapping

(defun vowls--changes-since (version)
  "Return the changes since VERSION, oldest first, or `lost'.
Return `lost' when the change log no longer reaches VERSION."
  (let ((changes (cl-loop for c in vowls--change-log
                          while (> (car c) version) collect c)))
    (cond ((= version vowls--version) nil)
          ((and changes (= (car (car (last changes))) (1+ version))) (nreverse changes))
          (t 'lost))))

(defun vowls-map-region (beg end version)
  "Return (BEG . END), a region at VERSION, in the current text, or nil.
Return nil when a change since VERSION was made inside the region, or
when the change log no longer reaches VERSION.  An insertion right at
END leaves the region before it."
  (let ((changes (vowls--changes-since version)))
    (unless (eq changes 'lost)
      (catch 'conflict
        (dolist (c changes (cons beg end))
          (pcase-let ((`(,_ ,cbeg ,old ,new) c))
            (cond ((>= cbeg end))
                  ((<= (+ cbeg old) beg)
                   (setq beg (+ beg (- new old)) end (+ end (- new old))))
                  (t (throw 'conflict nil)))))))))

(defun vowls-map-position (pos version)
  "Return POS, a position at VERSION, in the current text, or nil."
  (car (vowls-map-region pos pos version)))

;;; Sending

(defun vowls--server-sync-kind (server)
  "Return the text document sync kind of SERVER: 0, 1 (full) or 2 (incremental)."
  (let ((sync (vowls-server-capable server :textDocumentSync)))
    (cond ((integerp sync) sync)
          ((listp sync) (or (plist-get sync :change) 0))
          (t 0))))

(defun vowls--did-open (server)
  "Open the document of the current buffer in SERVER once it is ready."
  (let ((buffer (current-buffer)))
    (vowls-server-when-ready
     server
     (lambda ()
       (when (and (buffer-live-p buffer)
                  (buffer-local-value 'vowls-mode buffer)
                  (memq server (buffer-local-value 'vowls--servers buffer))
                  (vowls-server-ready-p server))
         (with-current-buffer buffer
           (unless (memq server vowls--opened)
             (let ((version vowls--version))
               (jsonrpc-notify
                server :textDocument/didOpen
                (list :textDocument
                      (list :uri (plist-get (vowls-text-document) :uri)
                            :languageId (or vowls--language-id (vowls-server-language-id server) "")
                            :version version
                            :text (save-restriction
                                    (widen)
                                    (buffer-substring-no-properties (point-min) (point-max))))))
               (push server vowls--opened)
               (cl-pushnew buffer (vowls-server-buffers server))
               (setf (alist-get server vowls--server-versions) version)
               (unless vowls--pending-changes
                 (setq vowls--last-tick (buffer-chars-modified-tick)))))
           ;; What depends on the server's view of the document, such as
           ;; semantic tokens, can be asked for now.
           (run-hooks 'vowls-document-send-functions)))))))

(defun vowls--change-event (change server)
  "Return the TextDocumentContentChangeEvent of CHANGE for SERVER."
  (pcase-let ((`(,_ ,sline ,sprefix ,eline ,eprefix ,text) change)
              (encoding (vowls-server-position-encoding server)))
    (list :range (list :start (list :line sline :character (vowls--units sprefix encoding))
                       :end (list :line eline :character (vowls--units eprefix encoding)))
          :text text)))

(defun vowls-send-changes ()
  "Send the pending changes of the current buffer to its servers."
  (when vowls--send-timer
    (cancel-timer vowls--send-timer)
    (setq vowls--send-timer nil))
  (when vowls--pending-changes
    (let* ((changes (reverse vowls--pending-changes))
           (version vowls--version)
           (doc (list :uri (plist-get (vowls--opened-text-document) :uri) :version version))
           full-text)
      (setq vowls--pending-changes nil
            vowls--sent-snapshot nil
            vowls--last-tick (buffer-chars-modified-tick))
      (dolist (server vowls--opened)
        (when (jsonrpc-running-p server)
          (let* ((kind (vowls--server-sync-kind server))
                 (sent (alist-get server vowls--server-versions))
                 (newer (seq-drop-while (lambda (change) (<= (car change) sent)) changes)))
            (when (and newer (/= kind 0))
              (jsonrpc-notify
               server :textDocument/didChange
               (list :textDocument doc
                     :contentChanges
                     (if (or (= kind 1) (cl-some (lambda (c) (eq (nth 2 c) 'full)) newer))
                         (vector (list :text (or full-text
                                                 (setq full-text
                                                       (save-restriction
                                                         (widen)
                                                         (buffer-substring-no-properties
                                                          (point-min) (point-max)))))))
                       (vconcat (mapcar (lambda (c) (vowls--change-event c server)) newer)))))
              (setf (alist-get server vowls--server-versions) version))))))
    (run-hooks 'vowls-document-send-functions)))

(defun vowls--before-change (beg end)
  "Remember the LSP positions of BEG and END before they change.
An error here would make Emacs drop the hook, so an error only makes
the next change send the whole document."
  (when (cl-some #'vowls-server-live-p vowls--servers)
    (condition-case err
        (let ((tick (buffer-chars-modified-tick)))
          (if (and vowls--last-tick (/= vowls--last-tick tick))
              (progn
                (vowls--invalidate-line-cache)
                (setq vowls--before-change nil
                      vowls--sent-snapshot nil))
            (save-restriction
              (widen)
              (when (and (null vowls--pending-changes) vowls--opened)
                (setq vowls--sent-snapshot
                      (cons vowls--version
                            (buffer-substring-no-properties (point-min) (point-max)))))
              ;; END first, so the line cache is left at BEG, before the change.
              (let* ((e (vowls--line-prefix end))
                     (s (vowls--line-prefix beg)))
                (setq vowls--before-change (list beg end (car s) (cdr s) (car e) (cdr e)))))))
      (error
       (vowls--invalidate-line-cache)
       (setq vowls--before-change nil)
       (message "[vowls] %s" (error-message-string err))))))

(defun vowls--after-change (beg end old-len)
  "Record the change of OLD-LEN characters at BEG to END."
  (when (cl-some #'vowls-server-live-p vowls--servers)
    (cl-incf vowls--version)
    (let ((tick (buffer-chars-modified-tick)))
      (setq vowls--last-tick tick)
      (when vowls--line-cache
        (if (or (< beg (car vowls--line-cache))
                (null vowls--before-change)
                (not (consp (cdr vowls--line-cache))))
            (vowls--invalidate-line-cache)
          (setcar (cddr vowls--line-cache) tick))))
    (push (list vowls--version beg old-len (- end beg)) vowls--change-log)
    (when (> (cl-incf vowls--change-log-length) (* 2 vowls--change-log-limit))
      (setq vowls--change-log (seq-take vowls--change-log vowls--change-log-limit)
            vowls--change-log-length vowls--change-log-limit))
    (pcase-let ((`(,bbeg ,bend ,sline ,sprefix ,eline ,eprefix) vowls--before-change)
                (text (save-restriction
                        (widen)
                        (buffer-substring-no-properties beg end))))
      (setq vowls--before-change nil)
      (if (and bbeg (= bbeg beg) (= bend (+ beg old-len)))
          (push (list vowls--version sline sprefix eline eprefix text) vowls--pending-changes)
        (push (list vowls--version 0 'full 0 "" "") vowls--pending-changes)))
    (run-hook-with-args 'vowls-document-change-functions beg end old-len)
    (unless vowls--send-timer
      (let ((buffer (current-buffer)))
        (setq vowls--send-timer
              (run-with-idle-timer
               vowls-send-changes-idle-time nil
               (lambda ()
                 (when (buffer-live-p buffer)
                   (with-current-buffer buffer
                     (setq vowls--send-timer nil)
                     (vowls-send-changes))))))))))

(defun vowls--send-changes-before-request (_server)
  "Send the pending changes of the current buffer before a request."
  (when vowls--pending-changes
    (vowls-send-changes)))

(add-hook 'vowls-before-request-functions #'vowls--send-changes-before-request)

(defun vowls--did-save ()
  "Tell the servers the current buffer was saved."
  (vowls-send-changes)
  (dolist (server vowls--opened)
    (when (jsonrpc-running-p server)
      (let* ((sync (vowls-server-capable server :textDocumentSync))
             (save (and (listp sync) (plist-get sync :save))))
        (when (or (not (listp sync)) (vowls-server-capable-p server :textDocumentSync :save))
          (jsonrpc-notify server :textDocument/didSave
                          (append (list :textDocument (vowls-text-document))
                                  (when (and (listp save) (eq (plist-get save :includeText) t))
                                    (list :text (save-restriction
                                                  (widen)
                                                  (buffer-substring-no-properties
                                                   (point-min) (point-max))))))))))))

(defun vowls--close-document (server)
  "Close the document of the current buffer in SERVER."
  (when (and (memq server vowls--opened) (jsonrpc-running-p server))
    (jsonrpc-notify server :textDocument/didClose
                    (list :textDocument (vowls--opened-text-document))))
  (setf (vowls-server-buffers server)
        (delq (current-buffer) (vowls-server-buffers server)))
  (setq vowls--opened (delq server vowls--opened)
        vowls--server-versions (assq-delete-all server vowls--server-versions)))

(defun vowls--did-close ()
  "Close the document of the current buffer in its servers."
  (mapc #'vowls--close-document (copy-sequence vowls--opened)))

(defun vowls--visited-file-changed ()
  "Detach or reopen the document when the buffer's visited file changes."
  (cond
   ((null buffer-file-name)
    (when vowls-mode
      (vowls-mode -1)))
   ((and vowls--uri-cache
         (not (equal (car vowls--uri-cache) buffer-file-name)))
    (vowls-send-changes)
    (vowls--did-close)
    (vowls--diagnostics-teardown)
    (setq vowls--uri-cache nil)
    (vowls--diagnostics-setup)
    (dolist (server vowls--servers)
      (vowls--did-open server)
      (vowls--diagnostics-start server)))))


;;; Text edits

(defun vowls--edit-regions (edits server)
  "Return the list of (BEG END TEXT) of the LSP text EDITS for SERVER."
  (mapcar (lambda (edit)
            (let ((r (vowls-lsp-range-to-region (plist-get edit :range) server)))
              (list (car r) (cdr r) (plist-get edit :newText))))
          (append edits nil)))

(defun vowls-edit-regions-at-version (edits server version)
  "Return the regions of EDITS from SERVER at VERSION in the current text.
Each element is (BEG END TEXT).  Return nil when an edit overlaps a
change made since VERSION, or when the text at VERSION is not kept."
  (if (= version vowls--version)
      (save-restriction (widen) (vowls--edit-regions edits server))
    (when-let* ((snapshot (vowls--text-at-version version)))
      (let ((old (with-temp-buffer
                   (insert snapshot)
                   (vowls--edit-regions edits server))))
        (catch 'conflict
          (mapcar (lambda (r)
                    (let ((mapped (vowls-map-region (nth 0 r) (nth 1 r) version)))
                      (unless mapped (throw 'conflict nil))
                      (list (car mapped) (cdr mapped) (nth 2 r))))
                  old))))))

(defconst vowls--replace-region-limit 200000
  "Maximum combined character count replaced via `replace-region-contents'.")

(defun vowls-apply-regions (regions)
  "Replace each (BEG END TEXT) of REGIONS, which must not overlap.
Non-empty replacements at a start position run before insertions there,
and insertions at the same start preserve their original order."
  (let ((i 0))
    (save-restriction
      (widen)
      (atomic-change-group
        (dolist (r (sort (mapcar (lambda (r) (cons (cl-incf i) r)) regions)
                         (lambda (a b)
                           (or (> (nth 1 a) (nth 1 b))
                               (and (= (nth 1 a) (nth 1 b))
                                    (or (> (nth 2 a) (nth 2 b))
                                        (and (= (nth 2 a) (nth 2 b))
                                             (> (car a) (car b)))))))))
          (pcase-let ((`(,_ ,beg ,end ,text) r))
            (unless (string= text (buffer-substring-no-properties beg end))
              (if (and (< beg end)
                       (not (string-empty-p text))
                       (<= (+ (- end beg) (length text)) vowls--replace-region-limit))
                  (replace-region-contents beg end text 0.05)
                (save-excursion
                  (goto-char beg)
                  (delete-region beg end)
                  (insert text))))))))))

(defvar-local vowls--propertize-timer nil
  "Timer that renews the syntax properties after edits.")

(defconst vowls--propertize-step 30000
  "Number of characters whose syntax properties are renewed at a time.")

(defun vowls--propertize-ahead (from to)
  "Renew the syntax properties from FROM to TO, a step at a time.
An edit makes Emacs compute them again up to the text that is shown,
which the next key would wait for in a long file.  Stop while input
waits, and go on when it was handled."
  (when vowls--propertize-timer (cancel-timer vowls--propertize-timer))
  (let ((buffer (current-buffer)))
    (setq vowls--propertize-timer
          (run-with-timer
           0.005 nil
           (lambda ()
             (when (buffer-live-p buffer)
               (with-current-buffer buffer
                 (setq vowls--propertize-timer nil)
                 (if (input-pending-p)
                     (vowls--propertize-ahead from to)
                   (let ((next (min to (+ from vowls--propertize-step) (point-max))))
                     ;; `syntax-ppss' moves point.
                     (save-excursion
                       (save-restriction
                         (widen)
                         (syntax-propertize next)
                         (syntax-ppss next)))
                     (when (< next (min to (point-max)))
                       (vowls--propertize-ahead next to)))))))))))

(defun vowls--propertize-after-edits (beg)
  "Renew the syntax properties from BEG to what is shown of the buffer."
  (when-let* ((window (get-buffer-window))
              (end (window-end window)))
    (when (and parse-sexp-lookup-properties
               (> (- end beg) vowls--propertize-step))
      (vowls--propertize-ahead beg end))))

(defun vowls-apply-text-edits (edits server &optional version)
  "Apply the LSP text EDITS from SERVER to the current buffer.
VERSION is the document version the edits were computed for; when it
is older than the current one, the edits are moved over the changes
since then.  Return nil without changing anything when an edit
overlaps such a change, and t otherwise."
  (if (seq-empty-p edits)
      t
    (when-let* ((regions (vowls-edit-regions-at-version edits server (or version vowls--version))))
      (vowls-apply-regions regions)
      (vowls--propertize-after-edits (apply #'min (mapcar #'car regions)))
      t)))

(defvar-local vowls--snapshots nil
  "Alist of (VERSION . TEXT) of document texts kept for edits that arrive late.")

(defvar-local vowls--snapshot-counts nil
  "Alist of (VERSION . COUNT) of active holds on `vowls--snapshots'.")

(defun vowls-snapshot ()
  "Keep the text of the current version and return the version.
Call `vowls-release-snapshot' once the request using this snapshot settles."
  (unless (assq vowls--version vowls--snapshots)
    (push (cons vowls--version (save-restriction
                                 (widen)
                                 (buffer-substring-no-properties (point-min) (point-max))))
          vowls--snapshots)
    (when (> (length vowls--snapshots) 4)
      (let ((unheld (cl-find-if (lambda (entry)
                                  (<= (or (alist-get (car entry) vowls--snapshot-counts) 0) 0))
                                (reverse (cdr vowls--snapshots)))))
        (if unheld
            (setq vowls--snapshots (assq-delete-all (car unheld) vowls--snapshots)
                  vowls--snapshot-counts (assq-delete-all (car unheld) vowls--snapshot-counts))
          (dolist (dropped (nthcdr 4 vowls--snapshots))
            (setq vowls--snapshot-counts
                  (assq-delete-all (car dropped) vowls--snapshot-counts)))
          (setq vowls--snapshots (seq-take vowls--snapshots 4))))))
  (cl-incf (alist-get vowls--version vowls--snapshot-counts 0))
  vowls--version)

(defun vowls-retain-snapshot (version)
  "Increment the hold count of snapshot VERSION in the current buffer."
  (when (assq version vowls--snapshots)
    (cl-incf (alist-get version vowls--snapshot-counts 0)))
  version)

(defun vowls-release-snapshot (version &optional buffer)
  "Release one hold on snapshot VERSION in BUFFER or the current buffer."
  (let ((buf (or buffer (current-buffer))))
    (when (and (integerp version) (buffer-live-p buf))
      (with-current-buffer buf
        (when-let* ((cell (assq version vowls--snapshot-counts)))
          (if (> (cl-decf (cdr cell)) 0)
              nil
            (setq vowls--snapshot-counts (assq-delete-all version vowls--snapshot-counts)
                  vowls--snapshots (assq-delete-all version vowls--snapshots))))))))

(defun vowls--text-at-version (version)
  "Return the text of the document at VERSION, or nil if it is not kept."
  (or (cdr (assq version vowls--snapshots))
      (and (eql (car vowls--sent-snapshot) version)
           (cdr vowls--sent-snapshot))))

(defun vowls--document-teardown ()
  "Release the timers and document sync state of the current buffer."
  (when vowls--send-timer (cancel-timer vowls--send-timer))
  (when vowls--propertize-timer (cancel-timer vowls--propertize-timer))
  (vowls--invalidate-line-cache)
  (cl-incf vowls--version)
  (setq vowls--send-timer nil vowls--propertize-timer nil
        vowls--server-versions nil vowls--snapshots nil
        vowls--snapshot-counts nil vowls--pending-changes nil
        vowls--before-change nil vowls--sent-snapshot nil vowls--last-tick nil
        vowls--change-log nil vowls--change-log-length 0 vowls--uri-cache nil))

(provide 'vowls-document)

;;; vowls-document.el ends here
