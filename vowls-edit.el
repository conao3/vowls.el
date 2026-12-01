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

(defcustom vowls-format-on-save nil
  "Non-nil means format the buffer when it is saved."
  :type 'boolean
  :group 'vowls)

(defcustom vowls-format-idle-time 0.5
  "Seconds of idle time after which the formatting for saving is computed.
It is also the idle time after which a formatting that conflicted with
typing is requested again."
  :type 'number
  :group 'vowls)

(defcustom vowls-format-on-save-resave t
  "Non-nil means save again after a formatting that arrived after saving."
  :type 'boolean
  :group 'vowls)

(defcustom vowls-on-type-formatting t
  "Non-nil means ask the servers to format after their trigger characters."
  :type 'boolean
  :group 'vowls)

(defvar-local vowls--format-token nil
  "Token of the formatting request in flight.")

(defvar-local vowls--format-retry-timer nil)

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
  (let ((version (vowls-snapshot))
        (token (vowls-token-create)))
    (vowls-token-cancel vowls--format-token)
    (setq vowls--format-token token)
    (vow-then (vowls-request server (if beg :textDocument/rangeFormatting :textDocument/formatting)
                             (vowls--formatting-params server beg end)
                             :token token)
              (lambda (edits) (cons version edits)))))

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
When the edits conflict with typing, call RETRY once typing stops."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (unless (vowls-apply-text-edits (cdr answer) server (car answer))
        (vowls--retry-format buffer retry)))))

(defun vowls--format-failed (buffer retry)
  "Return a rejection handler of a formatting request in BUFFER.
A request the server dropped because the document changed is sent
again with RETRY once typing stops."
  (lambda (reason)
    (if (and (eq (car-safe reason) 'vowls-server-error)
             (eql (nth 1 reason) vowls--content-modified)
             (buffer-live-p buffer))
        (vowls--retry-format buffer retry)
      (vow-rejected reason))))

(defun vowls-format-buffer ()
  "Format the buffer with its server, without waiting for the answer.
The edits are applied when they arrive; typing goes on meanwhile."
  (interactive)
  (let ((server (or (vowls-server-for :formatting)
                    (user-error "[vowls] No server formats this buffer")))
        (buffer (current-buffer)))
    (vowls-ignore-cancelled
     (vow-then (vowls--request-format server)
               (lambda (answer)
                 (vowls--apply-format buffer server answer #'vowls-format-buffer))
               (vowls--format-failed buffer #'vowls-format-buffer)))))

(defun vowls-format-region (beg end)
  "Format the region from BEG to END with its server, without waiting."
  (interactive "r")
  (let ((server (or (vowls-server-for :range-formatting)
                    (user-error "[vowls] No server formats regions here")))
        (buffer (current-buffer))
        (b (copy-marker beg)) (e (copy-marker end t)))
    (vowls-ignore-cancelled
     (vow-then (vowls--request-format server beg end)
               (lambda (answer)
                 (vowls--apply-format buffer server answer
                                      (lambda () (vowls-format-region b e))))
               (vowls--format-failed buffer (lambda () (vowls-format-region b e)))))))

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
       (vow-then (vowls-request server :textDocument/formatting
                                (vowls--formatting-params server) :token token)
                 (lambda (edits)
                   (when (buffer-live-p buffer)
                     (with-current-buffer buffer
                       (setq vowls--save-format (cons version edits))))))))))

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
                     (when (buffer-live-p buffer)
                       (with-current-buffer buffer
                         (when (equal buffer-file-name file)
                           (let ((unchanged (eql (buffer-chars-modified-tick) tick)))
                             (when (and (vowls-apply-text-edits (cdr answer) server (car answer))
                                        unchanged
                                        vowls-format-on-save-resave
                                        (buffer-modified-p))
                               (let ((vowls--resaving t))
                                 (save-buffer))))))))))))))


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

(defun vowls--workspace-edit-regions (edit server versions)
  "Return the mapped regions of EDIT from SERVER by buffer.
VERSIONS holds the versions at request time for unversioned edits."
  (let (changes buffers)
    (dolist (change (append (plist-get edit :documentChanges) nil))
      (let ((doc (plist-get change :textDocument)))
        (unless doc (error "Unsupported workspace resource operation"))
        (push (list (plist-get doc :uri) (plist-get doc :version)
                    (plist-get change :edits))
              changes)))
    (cl-loop for (key value) on (plist-get edit :changes) by #'cddr
             do (push (list (substring (symbol-name key) 1) nil value) changes))
    (pcase-dolist (`(,uri ,version ,edits) (nreverse changes))
      (let* ((file (vowls-uri-to-path uri server))
             (open (vowls--file-buffer file)))
        (when (and (integerp version)
                   (not (and open (= version (buffer-local-value 'vowls--version open)))))
          (error "The document version changed for %s" file))
        (unless (seq-empty-p edits)
          (with-current-buffer (or open (find-file-noselect file))
            (let* ((base (if (integerp version)
                             version
                           (or (alist-get file versions nil nil #'equal) vowls--version)))
                   (regions (vowls-edit-regions-at-version edits server base)))
              (unless regions (error "The text changed in %s" file))
              (let ((entry (assq (current-buffer) buffers)))
                (if entry
                    (nconc entry regions)
                  (push (cl-list* (current-buffer) (buffer-chars-modified-tick) regions) buffers))))))))
    (pcase-dolist (`(,buffer ,tick . ,regions) buffers)
      (with-current-buffer buffer
        (unless (= tick (buffer-chars-modified-tick))
          (error "The text changed in %s" buffer-file-name))
        (save-restriction
          (widen)
          (let ((previous-end (point-min)))
            (pcase-dolist (`(,beg ,end ,text) (sort (copy-sequence regions) :key #'car))
              (unless (and (<= previous-end beg end (point-max)) (stringp text))
                (error "Invalid or overlapping edits in %s" buffer-file-name))
              (setq previous-end end))))))
    buffers))

(defun vowls-apply-workspace-edit (edit server versions)
  "Apply the LSP WorkspaceEdit EDIT from SERVER.
VERSIONS is an alist of (FILE . VERSION) of the documents when the
request was sent.  Return non-nil if all edits were applied."
  (condition-case err
      (let* ((buffers (vowls--workspace-edit-regions edit server versions))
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
            (cancel-change-group group)))
        t)
    (error (message "[vowls] Workspace edit failed: %s" (error-message-string err)) nil)))

(defun vowls--workspace-versions ()
  "Return an alist of (FILE . VERSION) of every buffer with servers."
  (cl-loop for buffer in (buffer-list)
           when (buffer-local-value 'vowls--servers buffer)
           collect (with-current-buffer buffer
                     (vowls-snapshot)
                     (cons buffer-file-name vowls--version))))

(defun vowls--handle-apply-edit (server params)
  "Apply the workspace edit SERVER asked for in PARAMS."
  (list :applied (if (vowls-apply-workspace-edit (plist-get params :edit) server nil)
                     t :json-false)))

(add-to-list 'vowls-server-request-handlers
             (cons 'workspace/applyEdit #'vowls--handle-apply-edit))


;;; Rename

(defun vowls-rename (new-name)
  "Rename the symbol at point to NEW-NAME without waiting for the server."
  (interactive
   (list (read-from-minibuffer (format "Rename `%s' to: " (or (thing-at-point 'symbol t) ""))
                               (thing-at-point 'symbol t))))
  (let ((server (or (vowls-server-for :rename)
                    (user-error "[vowls] No server renames here")))
        (versions (vowls--workspace-versions)))
    (vowls-ignore-cancelled
     (vow-then (vowls-request server :textDocument/rename
                              (append (vowls-position-params server) (list :newName new-name)))
               (lambda (edit)
                 (if edit
                     (vowls-apply-workspace-edit edit server versions)
                   (message "[vowls] Nothing to rename")))))))


;;; Code actions

(defun vowls--code-action-params (server beg end)
  "Return the params of a code action request to SERVER for BEG to END."
  (list :textDocument (vowls-text-document)
        :range (vowls-region-to-lsp-range beg end server)
        :context (list :diagnostics
                       (vconcat
                        (cl-loop for d in (alist-get server (bound-and-true-p vowls--diagnostics))
                                 for r = (vowls-lsp-range-to-region (plist-get d :range) server)
                                 when (and (<= (car r) end) (>= (cdr r) beg))
                                 collect d)))))

(defun vowls--run-code-action (server action versions)
  "Run the code ACTION from SERVER, resolving it first if needed."
  (let ((resolve (if (and (not (plist-get action :edit)) (plist-get action :data)
                          (vowls-server-capable-p server :codeActionProvider :resolveProvider))
                     (vowls-request server :codeAction/resolve action)
                   (vow-resolved action))))
    (vowls-ignore-cancelled
     (vow-then resolve
               (lambda (action)
                 (when-let* ((edit (plist-get action :edit)))
                   (unless (vowls-apply-workspace-edit edit server versions)
                     (setq action nil)))
                 (when-let* ((command (plist-get action :command)))
                   (if (stringp command)
                       (vowls-request server :workspace/executeCommand
                                      (list :command command :arguments (plist-get action :arguments)))
                     (vowls-request server :workspace/executeCommand
                                    (list :command (plist-get command :command)
                                          :arguments (plist-get command :arguments))))))))))

(defun vowls-code-actions (beg end)
  "Ask the servers for code actions from BEG to END and offer them later.
The question is asked only if point has not moved meanwhile."
  (interactive (if (use-region-p) (list (region-beginning) (region-end)) (list (point) (point))))
  (let* ((buffer (current-buffer))
         (point (point))
         (servers (or (vowls-servers-for :code-actions)
                      (user-error "[vowls] No server offers code actions here")))
         (versions (vowls--workspace-versions)))
    (vowls-ignore-cancelled
     (vow-then
      (vow-all-settled
       (mapcar (lambda (s) (vowls-request s :textDocument/codeAction
                                          (vowls--code-action-params s beg end)))
               servers))
      (lambda (settled)
        (when (and (buffer-live-p buffer) (eq (current-buffer) buffer) (= (point) point))
          (let ((choices
                 (cl-loop for s in settled for server in servers
                          when (eq (plist-get s :status) 'fulfilled)
                          nconc (cl-loop for a across (or (plist-get s :value) [])
                                         collect (cons (format "%s (%s)" (plist-get a :title)
                                                               (vowls-server-name server))
                                                       (cons server a))))))
            (if (null choices)
                (message "[vowls] No code actions here")
              (let* ((choice (completing-read "Code action: " choices nil t))
                     (entry (cdr (assoc choice choices))))
                (vowls--run-code-action (car entry) (cdr entry) versions))))))))))


(defun vowls--edit-setup ()
  "Set up formatting on save and on-type formatting in the current buffer."
  (add-hook 'before-save-hook #'vowls--before-save nil t)
  (add-hook 'after-save-hook #'vowls--format-after-save 10 t)
  (add-hook 'vowls-document-change-functions #'vowls--schedule-save-format nil t)
  (add-hook 'post-self-insert-hook #'vowls--on-type-format nil t))

(defun vowls--edit-teardown ()
  "Remove the formatting hooks of the current buffer."
  (remove-hook 'before-save-hook #'vowls--before-save t)
  (remove-hook 'after-save-hook #'vowls--format-after-save t)
  (remove-hook 'vowls-document-change-functions #'vowls--schedule-save-format t)
  (remove-hook 'post-self-insert-hook #'vowls--on-type-format t)
  (vowls-token-cancel vowls--format-token)
  (vowls-token-cancel vowls--save-format-token))

(provide 'vowls-edit)

;;; vowls-edit.el ends here
