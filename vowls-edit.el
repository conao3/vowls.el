;;; vowls-edit.el --- Formatting, rename and code actions for vowls  -*- lexical-binding: t; -*-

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

;; Every command here sends its request and returns at once.  When the
;; answer arrives, its edits are applied if the text they change was
;; not edited in the meantime: edits computed for an older version are
;; moved over the changes since then.  When an edit overlaps such a
;; change, formatting is requested again once typing stops, and other
;; answers are dropped with a message.

;;; Code:

(require 'cl-lib)
(require 'vowls-route)
(require 'vowls-xref)

(defcustom vowls-format-on-save nil
  "Non-nil means format the buffer when it is saved."
  :type 'boolean
  :group 'vowls
  :package-version '(vowls . "0.2.0"))

(defcustom vowls-format-idle-time 0.5
  "Seconds of idle time after which the formatting for saving is computed.
It is also the idle time after which a formatting that conflicted with
typing is requested again."
  :type 'number
  :group 'vowls
  :package-version '(vowls . "0.2.0"))

(defcustom vowls-format-on-save-resave t
  "Non-nil means save again after a formatting that arrived after saving."
  :type 'boolean
  :group 'vowls
  :package-version '(vowls . "0.2.0"))

(defcustom vowls-on-type-formatting t
  "Non-nil means ask the servers to format after their trigger characters."
  :type 'boolean
  :group 'vowls
  :package-version '(vowls . "0.2.0"))

(defvar-local vowls--format-token nil
  "Token of the formatting request in flight.")

(defvar-local vowls--format-retry-timer nil)

(defvar-local vowls--format-markers nil
  "Cons (BEG . END) of markers tracking an active `vowls-format-region'.")

(defun vowls--clear-format-markers (&optional buffer)
  "Release `vowls--format-markers' in BUFFER or the current buffer."
  (let ((buf (or buffer (current-buffer))))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (when vowls--format-markers
          (set-marker (car vowls--format-markers) nil)
          (set-marker (cdr vowls--format-markers) nil)
          (setq vowls--format-markers nil))))))

(defvar-local vowls--save-format nil
  "(VERSION . EDITS) of the formatting computed for saving.")

(defvar-local vowls--save-format-timer nil)

(defvar-local vowls--save-format-token nil)

(defvar-local vowls--save-format-needed nil
  "Non-nil when the save in progress needs a formatting request.")

(defvar-local vowls--resaving nil
  "Non-nil while the buffer is saved again after a late formatting.")


;;; Formatting

(defun vowls--formatting-params (server &optional beg end)
  "Return the params of a formatting request to SERVER, of BEG to END if given."
  (append (list :textDocument (vowls-text-document)
                :options (list :tabSize tab-width
                               :insertSpaces (if indent-tabs-mode :json-false t)
                               :trimTrailingWhitespace t
                               :insertFinalNewline t))
          (when beg (list :range (vowls-region-to-lsp-range beg end server)))))

(defun vowls--request-format (server &optional beg end)
  "Return a vow for (VERSION . EDITS) of formatting the buffer with SERVER.
With BEG and END, format that region."
  (let ((buffer (current-buffer))
        (version (vowls-snapshot))
        (token (vowls-token-create)))
    (vowls-token-cancel vowls--format-token)
    (setq vowls--format-token token)
    (vow-then (vowls-request server (if beg :textDocument/rangeFormatting :textDocument/formatting)
                             (vowls--formatting-params server beg end)
                             :token token)
              (lambda (edits) (cons version edits))
              (lambda (reason)
                (vowls-release-snapshot version buffer)
                (vow-rejected reason)))))

(defun vowls--retry-format (buffer retry)
  "Call RETRY in BUFFER once typing stops for `vowls-format-idle-time'."
  (with-current-buffer buffer
    (when vowls--format-retry-timer (cancel-timer vowls--format-retry-timer))
    (setq vowls--format-retry-timer
          (run-with-idle-timer vowls-format-idle-time nil
                               (lambda ()
                                 (when (buffer-live-p buffer)
                                   (with-current-buffer buffer
                                     (setq vowls--format-retry-timer nil)
                                     (funcall retry))))))))

(defun vowls--apply-format (buffer server answer retry)
  "Apply ANSWER, (VERSION . EDITS) from SERVER, in BUFFER.
When the edits conflict with typing, call RETRY once typing stops.
Return non-nil when a retry was scheduled."
  (unwind-protect
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (if (vowls-apply-text-edits (cdr answer) server (car answer))
              nil
            (vowls--retry-format buffer retry)
            t)))
    (vowls-release-snapshot (car answer) buffer)))

(defun vowls--format-failed (buffer retry)
  "Return a rejection handler of a formatting request in BUFFER.
A request the server dropped because the document changed is sent
again with RETRY once typing stops."
  (lambda (reason)
    (if (and (eq (car-safe reason) 'vowls-server-error)
             (eql (nth 1 reason) vowls--content-modified)
             (buffer-live-p buffer))
        (progn
          (vowls--retry-format buffer retry)
          'retry)
      (vow-rejected reason))))

(defun vowls-format-buffer ()
  "Format the buffer with its server, without waiting for the answer.
The edits are applied when they arrive; typing goes on meanwhile."
  (interactive)
  (let ((server (or (vowls-server-for :formatting)
                    (user-error "[vowls] No server formats this buffer")))
        (buffer (current-buffer)))
    (when vowls--format-retry-timer
      (cancel-timer vowls--format-retry-timer)
      (setq vowls--format-retry-timer nil))
    (vowls--clear-format-markers)
    (vowls-ignore-cancelled
     (vow-then (vowls--request-format server)
               (lambda (answer)
                 (vowls--apply-format buffer server answer #'vowls-format-buffer))
               (vowls--format-failed buffer #'vowls-format-buffer)))))

(defun vowls-format-region (beg end)
  "Format the region from BEG to END with its server, without waiting."
  (interactive "r")
  (let* ((server (or (vowls-server-for :range-formatting)
                     (user-error "[vowls] No server formats regions here")))
         (buffer (current-buffer))
         (beg-pos (+ 0 beg))
         (end-pos (+ 0 end)))
    (when vowls--format-retry-timer
      (cancel-timer vowls--format-retry-timer)
      (setq vowls--format-retry-timer nil))
    (vowls--clear-format-markers)
    (let* ((b (copy-marker beg-pos))
           (e (copy-marker end-pos t))
           (pair (cons b e))
           (retrying nil))
      (setq vowls--format-markers pair)
      (vowls-ignore-cancelled
       (vow-finally
        (vow-then (vowls--request-format server beg-pos end-pos)
                  (lambda (answer)
                    (when (vowls--apply-format
                           buffer server answer
                           (lambda ()
                             (when (and (marker-position b) (marker-position e))
                               (vowls-format-region b e))))
                      (setq retrying t)))
                  (lambda (reason)
                    (when (eq (funcall (vowls--format-failed
                                        buffer
                                        (lambda ()
                                          (when (and (marker-position b) (marker-position e))
                                            (vowls-format-region b e))))
                                       reason)
                              'retry)
                      (setq retrying t))))
        (lambda ()
          (unless retrying
            (when (and (buffer-live-p buffer)
                       (eq (buffer-local-value 'vowls--format-markers buffer) pair))
              (vowls--clear-format-markers buffer))
            (set-marker b nil)
            (set-marker e nil))))))))

(defun vowls-format ()
  "Format the active region, or the buffer when no region is active."
  (interactive)
  (if (use-region-p)
      (vowls-format-region (region-beginning) (region-end))
    (vowls-format-buffer)))


;;; Formatting on save

(defun vowls--prepare-save-format ()
  "Compute the formatting of the current version for the next save."
  (setq vowls--save-format-timer nil)
  (when-let* ((server (and vowls-format-on-save (vowls-server-for :formatting))))
    (let ((buffer (current-buffer))
          (token (vowls-token-create))
          (version (vowls-snapshot)))
      (vowls-token-cancel vowls--save-format-token)
      (setq vowls--save-format-token token)
      (vowls-ignore-cancelled
       (vow-finally
        (vow-then (vowls-request server :textDocument/formatting
                                 (vowls--formatting-params server) :token token)
                  (lambda (edits)
                    (when (buffer-live-p buffer)
                      (with-current-buffer buffer
                        (setq vowls--save-format (cons version edits))))))
        (lambda ()
          (vowls-release-snapshot version buffer)))))))

(defun vowls--schedule-save-format (&rest _)
  "Compute the formatting for saving once typing stops."
  (when vowls-format-on-save
    (setq vowls--save-format nil)
    (when vowls--save-format-timer (cancel-timer vowls--save-format-timer))
    (let ((buffer (current-buffer)))
      (setq vowls--save-format-timer
            (run-with-idle-timer vowls-format-idle-time nil
                                 (lambda ()
                                   (when (buffer-live-p buffer)
                                     (with-current-buffer buffer
                                       (vowls--prepare-save-format)))))))))

(defun vowls--before-save ()
  "Apply the formatting computed for this version before saving."
  (setq vowls--save-format-needed nil)
  (when (and vowls-format-on-save (not vowls--resaving))
    (let ((answer vowls--save-format))
      (setq vowls--save-format nil)
      (if (and answer (= (car answer) vowls--version))
          (when-let* ((server (vowls-server-for :formatting)))
            (vowls-apply-text-edits (cdr answer) server (car answer)))
        (setq vowls--save-format-needed t)))))

(defun vowls--format-after-save ()
  "Format the saved buffer and save again if it still has the saved text."
  (when vowls--save-format-needed
    (setq vowls--save-format-needed nil)
    (when-let* ((file buffer-file-name)
                (server (vowls-server-for :formatting)))
      (let ((buffer (current-buffer))
            (tick (unless (buffer-modified-p) (buffer-chars-modified-tick))))
        (vowls-ignore-cancelled
         (vow-then (vowls--request-format server)
                   (lambda (answer)
                     (unwind-protect
                         (when (buffer-live-p buffer)
                           (with-current-buffer buffer
                             (when (equal buffer-file-name file)
                               (let ((unchanged (eql (buffer-chars-modified-tick) tick)))
                                 (when (and (vowls-apply-text-edits (cdr answer) server (car answer))
                                            unchanged
                                            vowls-format-on-save-resave
                                            (buffer-modified-p))
                                   (let ((vowls--resaving t))
                                     (save-buffer)))))))
                       (vowls-release-snapshot (car answer) buffer)))))))))


;;; On-type formatting

(defvar-local vowls--on-type-triggers nil
  "(SERVER . CHARACTERS) of the on-type formatting of the current buffer.")

(defun vowls--on-type-server ()
  "Return (SERVER . CHARACTERS) of the on-type formatting, caching it."
  (let ((cached vowls--on-type-triggers))
    (if (and cached (vowls-server-live-p (car cached)))
        cached
      (when-let* ((server (vowls-server-for :on-type-formatting)))
        (let ((provider (vowls-server-capable server :documentOnTypeFormattingProvider)))
          (setq vowls--on-type-triggers
                (cons server
                      (mapcar #'string-to-char
                              (cons (plist-get provider :firstTriggerCharacter)
                                    (append (plist-get provider :moreTriggerCharacter) nil))))))))))

(defun vowls--on-type-format ()
  "Ask the server to format after a trigger character, applying the answer later."
  (when (and vowls-on-type-formatting (characterp last-command-event))
    (when-let* ((entry (vowls--on-type-server))
                (server (car entry)))
      (let ((char (char-to-string last-command-event)))
        (when (memq last-command-event (cdr entry))
          (let ((buffer (current-buffer))
                (version vowls--version))
            (vowls-ignore-cancelled
             (vow-then (vowls-request server :textDocument/onTypeFormatting
                                      (append (vowls--formatting-params server)
                                              (list :position (vowls-pos-to-lsp (point) server)
                                                    :ch char)))
                       (lambda (edits)
                         (when (buffer-live-p buffer)
                           (with-current-buffer buffer
                             ;; Typing since then makes the edits stale.
                             (when (= version vowls--version)
                               (let ((point (point)))
                                 (vowls-apply-text-edits edits server version)
                                 (when (string= char "\n") (goto-char (max point (point)))))))))))))))))


;;; Workspace edits

(defun vowls--cleanup-opened-buffers (buffers)
  "Kill BUFFERS that were newly visited for a failed workspace edit."
  (dolist (buffer buffers)
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (set-buffer-modified-p nil))
      (kill-buffer buffer))))

(defun vowls--workspace-edit-regions (edit server versions &optional opened-out)
  "Return the mapped regions of EDIT from SERVER by buffer.
VERSIONS holds the versions at request time for unversioned edits.
When OPENED-OUT is a cons cell, store newly visited buffers in its car."
  (let (changes validated buffers opened ok)
    (if-let* ((doc-changes (plist-get edit :documentChanges)))
        (dolist (change (append doc-changes nil))
          (let ((doc (plist-get change :textDocument)))
            (unless doc (error "Unsupported workspace resource operation"))
            (push (list (plist-get doc :uri) (plist-get doc :version)
                        (plist-get change :edits))
                  changes)))
      (cl-loop for (key value) on (plist-get edit :changes) by #'cddr
               do (push (list (substring (symbol-name key) 1) nil value) changes)))
    (pcase-dolist (`(,uri ,version ,edits) (nreverse changes))
      (let* ((file (vowls-uri-to-path uri server))
             (open (and file (vowls--file-buffer file))))
        (unless (and file
                     (or (not (vowls--uri-p file))
                         (and (vowls--uri-openable-p file) (file-writable-p file))))
          (error "Unsupported document URI: %s" uri))
        (when (and (integerp version)
                   (not (and open (= version (buffer-local-value 'vowls--version open)))))
          (error "The document version changed for %s" file))
        (seq-doseq (item edits)
          (unless (and (listp (plist-get item :range))
                       (stringp (plist-get item :newText)))
            (error "Invalid text edit in %s" file)))
        (unless (seq-empty-p edits)
          (push (list file version edits) validated))))
    (unwind-protect
        (progn
          (pcase-dolist (`(,file ,version ,edits) (nreverse validated))
            (let ((open (vowls--file-buffer file)))
              (unless open
                (setq open (let ((large-file-warning-threshold nil))
                             (find-file-noselect file t)))
                (push open opened)
                (when opened-out (setcar opened-out opened)))
              (with-current-buffer open
                (let* ((base (cond ((integerp version) version)
                                   ((and versions (alist-get file versions nil nil #'equal)))
                                   ((alist-get server vowls--server-versions))
                                   (t vowls--version)))
                       (regions (vowls-edit-regions-at-version edits server base)))
                  (unless regions (error "The text changed in %s" file))
                  (let ((entry (assq (current-buffer) buffers)))
                    (if entry
                        (nconc entry regions)
                      (push (cl-list* (current-buffer) (buffer-chars-modified-tick) regions)
                            buffers)))))))
          (pcase-dolist (`(,buffer ,tick . ,regions) buffers)
            (with-current-buffer buffer
              (unless (= tick (buffer-chars-modified-tick))
                (error "The text changed in %s" buffer-file-name))
              (save-restriction
                (widen)
                (let ((previous-end (point-min)))
                  (pcase-dolist (`(,beg ,end ,text)
                                 (sort (copy-sequence regions)
                                       (lambda (a b)
                                         (or (< (car a) (car b))
                                             (and (= (car a) (car b))
                                                  (< (cadr a) (cadr b)))))))
                    (unless (and (<= previous-end beg end (point-max)) (stringp text))
                      (error "Invalid or overlapping edits in %s" buffer-file-name))
                    (setq previous-end end))))))
          (setq ok t)
          buffers)
      (unless ok
        (vowls--cleanup-opened-buffers opened)
        (when opened-out (setcar opened-out nil))))))

(defun vowls--apply-workspace-edit-1 (edit server versions)
  "Apply EDIT from SERVER using VERSIONS; return (t) or (nil . REASON)."
  (let ((opened-cell (list nil)))
    (condition-case err
        (let* ((buffers (vowls--workspace-edit-regions edit server versions opened-cell))
               (group (cl-loop for (buffer . _) in buffers
                               nconc (prepare-change-group buffer)))
               (applied nil))
          (unwind-protect
              (progn
                (activate-change-group group)
                (pcase-dolist (`(,buffer ,_ . ,regions) buffers)
                  (with-current-buffer buffer
                    (vowls-apply-regions regions)
                    (vowls--propertize-after-edits (apply #'min (mapcar #'car regions)))))
                (setq applied t))
            (if applied
                (accept-change-group group)
              (cancel-change-group group)
              (vowls--cleanup-opened-buffers (car opened-cell))))
          (list t))
      (error
       (vowls--cleanup-opened-buffers (car opened-cell))
       (let ((reason (error-message-string err)))
         (message "[vowls] Workspace edit failed: %s" reason)
         (cons nil reason))))))

(defun vowls-apply-workspace-edit (edit server versions)
  "Apply the LSP WorkspaceEdit EDIT from SERVER.
VERSIONS is an alist of (FILE . VERSION) of the documents when the
request was sent.  Return non-nil if all edits were applied."
  (car (vowls--apply-workspace-edit-1 edit server versions)))

(defun vowls--workspace-versions (&optional servers)
  "Flush and snapshot live buffers of SERVERS, returning ((FILE . VERSION) ...)."
  (let* ((target (cond ((null servers) vowls--servers)
                       ((listp servers) servers)
                       (t (list servers))))
         (current (and buffer-file-name
                       (cl-some (lambda (s) (memq s vowls--servers)) target)
                       (list (current-buffer))))
         (buffers (delete-dups
                   (append current
                           (cl-loop for server in target
                                    append (copy-sequence (vowls-server-buffers server)))))))
    (cl-loop for buffer in buffers
             when (and (buffer-live-p buffer)
                       (buffer-local-value 'buffer-file-name buffer))
             collect (with-current-buffer buffer
                       (vowls-send-changes)
                       (vowls-snapshot)
                       (cons buffer-file-name vowls--version)))))

(defun vowls--release-workspace-versions (versions)
  "Release the snapshots recorded in VERSIONS."
  (pcase-dolist (`(,file . ,version) versions)
    (when-let* ((buffer (vowls--file-buffer file)))
      (vowls-release-snapshot version buffer))))

(defun vowls--handle-apply-edit (server params)
  "Apply the workspace edit SERVER asked for in PARAMS."
  (let ((res (vowls--apply-workspace-edit-1 (plist-get params :edit) server nil)))
    (if (car res)
        '(:applied t)
      (list :applied :json-false :failureReason (cdr res)))))

(add-to-list 'vowls-server-request-handlers
             (cons 'workspace/applyEdit #'vowls--handle-apply-edit))


;;; Rename

(defun vowls--rename-initial (server)
  "Return the initial rename text at point, asking SERVER if supported."
  (if (not (vowls-server-capable server :renameProvider :prepareProvider))
      (thing-at-point 'symbol t)
    (let* ((token (vowls-token-create))
           (prepared
            (unwind-protect
                (condition-case nil
                    (vow-wait-while-no-input
                     (vowls-request server :textDocument/prepareRename
                                    (vowls-position-params server) :token token)
                     vowls-xref-wait)
                  (vowls-server-error nil)
                  (vow-timeout (user-error "[vowls] Rename preparation timed out"))
                  (vow-interrupted (user-error "[vowls] Rename preparation interrupted")))
              (vowls-token-cancel token))))
      (unless prepared (user-error "[vowls] Cannot rename the symbol at point"))
      (or (plist-get prepared :placeholder)
          (when-let* ((range (or (plist-get prepared :range)
                                 (and (plist-get prepared :start) prepared)))
                      (region (vowls-lsp-range-to-region range server)))
            (buffer-substring-no-properties (car region) (cdr region)))
          (thing-at-point 'symbol t)))))

(defun vowls--rename-read ()
  "Prompt for the new name of the symbol at point."
  (let* ((server (or (vowls-server-for :rename)
                     (user-error "[vowls] No server renames here")))
         (initial (vowls--rename-initial server)))
    (read-from-minibuffer (format "Rename `%s' to: " (or initial "")) initial)))

(defun vowls-rename (new-name)
  "Rename the symbol at point to NEW-NAME.
Interactively, ask for a placeholder when the server supports it."
  (interactive (list (vowls--rename-read)))
  (let* ((server (or (vowls-server-for :rename)
                     (user-error "[vowls] No server renames here")))
         (versions (vowls--workspace-versions server)))
    (vowls-ignore-cancelled
     (vow-finally
      (vow-then (vowls-request server :textDocument/rename
                               (append (vowls-position-params server) (list :newName new-name)))
                (lambda (edit)
                  (if edit
                      (vowls-apply-workspace-edit edit server versions)
                    (message "[vowls] Nothing to rename"))))
      (lambda ()
        (vowls--release-workspace-versions versions))))))


;;; Code actions

(defvar-local vowls--code-action-token nil
  "Token for the current code action request.")

(defun vowls--cancel-code-action ()
  "Cancel the pending code action of the current buffer."
  (vowls-token-cancel vowls--code-action-token)
  (setq vowls--code-action-token nil))

(defun vowls--code-action-pre-command ()
  "Discard pending code actions when the user quits."
  (when (eq this-command 'keyboard-quit)
    (vowls--cancel-code-action)))

(defun vowls--code-action-params (server beg end &optional quickfix)
  "Return code action params for SERVER, BEG to END, and optionally QUICKFIX."
  (list :textDocument (vowls-text-document)
        :range (vowls-region-to-lsp-range beg end server)
        :context (append
                  (list :diagnostics
                        (vconcat
                         (cl-loop for d in (alist-get server (bound-and-true-p vowls--diagnostics))
                                  for r = (vowls-lsp-range-to-region (plist-get d :range) server)
                                  when (and (<= (car r) end) (>= (cdr r) beg))
                                  collect d)))
                  (when quickfix '(:only ["quickfix"])))))

(defun vowls--run-code-action (server action versions &optional token)
  "Run ACTION from SERVER against VERSIONS, resolving it with TOKEN if needed."
  (let ((resolve (if (and (not (plist-get action :edit)) (plist-get action :data)
                          (vowls-server-capable-p server :codeActionProvider :resolveProvider))
                     (vowls-request server :codeAction/resolve action :token token)
                   (vow-resolved action))))
    (vowls-ignore-cancelled
     (vow-then resolve
               (lambda (action)
                 (when (and token (vowls-token-cancelled token))
                   (setq action nil))
                 (when-let* ((edit (plist-get action :edit)))
                   (unless (vowls-apply-workspace-edit edit server versions)
                     (setq action nil)))
                 (when-let* ((command (plist-get action :command)))
                   (if (stringp command)
                       (vowls--execute-command server command (plist-get action :arguments))
                     (vowls--execute-command server (plist-get command :command)
                                             (plist-get command :arguments)))))))))

(defun vowls--auto-code-action (choices quickfix)
  "Return (automatic . ENTRY) when CHOICES for QUICKFIX needs no prompt."
  (let ((preferred (and quickfix
                        (cl-remove-if-not (lambda (choice)
                                            (eq (plist-get (cddr choice) :isPreferred) t))
                                          choices))))
    (cond
     ((null choices)
      (message "[vowls] %s" (if quickfix "No quick fixes here" "No code actions here"))
      '(automatic . nil))
     ((and quickfix (null (cdr choices)))
      (cons 'automatic (cdar choices)))
     ((and preferred (null (cdr preferred)))
      (cons 'automatic (cdar preferred))))))

(defun vowls--choose-code-action (choices quickfix)
  "Choose a code action from CHOICES, applying a unique QUICKFIX automatically."
  (if-let* ((auto (vowls--auto-code-action choices quickfix)))
      (cdr auto)
    (let ((counts (make-hash-table :test #'equal)))
      (dolist (choice choices)
        (cl-incf (gethash (car choice) counts 0)))
      (setq choices
            (cl-loop for choice in choices for i from 1
                     collect (if (> (gethash (car choice) counts) 1)
                                 (cons (format "%s [%d]" (car choice) i) (cdr choice))
                               choice)))
      (cdr (assoc (completing-read "Code action: " choices nil t) choices)))))

(defun vowls--code-actions (beg end quickfix)
  "Ask for code actions from BEG to END and offer only fixes when QUICKFIX is set."
  (let* ((buffer (current-buffer))
         (point (point))
         (window (and (eq buffer (window-buffer)) (selected-window)))
         (servers (or (vowls-servers-for :code-actions)
                      (user-error "[vowls] No server offers code actions here")))
         (versions (vowls--workspace-versions servers))
         (token (vowls-token-create)))
    (vowls--cancel-code-action)
    (setq vowls--code-action-token token)
    (vowls-ignore-cancelled
     (vow-finally
      (vow-then
       (vow-all-settled-keyed
        (mapcar (lambda (server)
                  (cons server (vowls-request server :textDocument/codeAction
                                              (vowls--code-action-params server beg end quickfix)
                                              :token token :timeout vowls-merge-timeout)))
                servers))
       (lambda (settled)
         (pcase-dolist (`(,server . ,result) settled)
           (vowls--report-timeout server (plist-get result :reason)))
         (when (and (buffer-live-p buffer)
                    (eq (current-buffer) buffer) (= (point) point)
                    (or (not window) (eq (selected-window) window))
                    (not (vowls-token-cancelled token)))
           (let* ((choices
                   (cl-loop for (server . result) in settled
                            for name = (or (plist-get (vowls-server-info server) :name)
                                           (vowls-server-name server))
                            when (eq (plist-get result :status) 'fulfilled)
                            nconc (cl-loop for action across (or (plist-get result :value) [])
                                           for kind = (plist-get action :kind)
                                           when (or (not quickfix)
                                                    (and (stringp kind)
                                                         (or (equal kind "quickfix")
                                                             (string-prefix-p "quickfix." kind))))
                                           collect (cons (format "%s (%s)" (plist-get action :title) name)
                                                         (cons server action)))))
                  (auto (vowls--auto-code-action choices quickfix)))
             (if auto
                 (when-let* ((entry (cdr auto)))
                   (vowls--run-code-action (car entry) (cdr entry) versions token))
               (pcase-let ((`(,done-vow ,done-resolve ,_) (vow-with-resolvers)))
                 (run-at-time
                  0 nil
                  (lambda ()
                    (let ((completed nil)
                          (action-vow nil))
                      (unwind-protect
                          (progn
                            (when (and (buffer-live-p buffer)
                                       (eq (current-buffer) buffer)
                                       (= (point) point)
                                       (or (not window) (eq (selected-window) window))
                                       (not (vowls-token-cancelled token)))
                              (when-let* ((entry (vowls--choose-code-action choices quickfix)))
                                (when (and (buffer-live-p buffer)
                                           (not (vowls-token-cancelled token)))
                                  (with-current-buffer buffer
                                    (setq action-vow
                                          (vowls--run-code-action (car entry) (cdr entry) versions token))))))
                            (setq completed t))
                        (unless completed
                          (vowls-token-cancel token))
                        (funcall done-resolve action-vow)))))
                 done-vow))))))
      (lambda ()
        (vowls--release-workspace-versions versions)
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (when (eq vowls--code-action-token token)
              (setq vowls--code-action-token nil)))))))))

(defun vowls-code-actions (beg end)
  "Ask the servers for code actions from BEG to END and offer them later.
The question is asked only if point has not moved meanwhile."
  (interactive (if (use-region-p) (list (region-beginning) (region-end)) (list (point) (point))))
  (vowls--code-actions beg end nil))

(defun vowls-code-action-quickfix (beg end)
  "Ask for quick fixes from BEG to END.
Apply the sole fix or sole preferred fix immediately when it arrives."
  (interactive (if (use-region-p) (list (region-beginning) (region-end)) (list (point) (point))))
  (vowls--code-actions beg end t))

(defun vowls--edit-setup ()
  "Set up formatting on save and on-type formatting in the current buffer."
  (add-hook 'before-save-hook #'vowls--before-save nil t)
  (add-hook 'after-save-hook #'vowls--format-after-save 10 t)
  (add-hook 'vowls-document-change-functions #'vowls--schedule-save-format nil t)
  (add-hook 'post-self-insert-hook #'vowls--on-type-format 90 t)
  (add-hook 'pre-command-hook #'vowls--code-action-pre-command nil t))

(defun vowls--edit-teardown ()
  "Remove the formatting hooks of the current buffer."
  (remove-hook 'before-save-hook #'vowls--before-save t)
  (remove-hook 'after-save-hook #'vowls--format-after-save t)
  (remove-hook 'vowls-document-change-functions #'vowls--schedule-save-format t)
  (remove-hook 'post-self-insert-hook #'vowls--on-type-format t)
  (remove-hook 'pre-command-hook #'vowls--code-action-pre-command t)
  (vowls--cancel-code-action)
  (when vowls--format-retry-timer (cancel-timer vowls--format-retry-timer))
  (when vowls--save-format-timer (cancel-timer vowls--save-format-timer))
  (setq vowls--format-retry-timer nil vowls--save-format-timer nil)
  (vowls--clear-format-markers)
  (vowls-token-cancel vowls--format-token)
  (vowls-token-cancel vowls--save-format-token))

(provide 'vowls-edit)

;;; vowls-edit.el ends here
