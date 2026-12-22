;;; vowls-xref.el --- Definitions, references and symbols for vowls  -*- lexical-binding: t; -*-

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

;; The xref backend `vowls' answers definitions within
;; `vowls-xref-wait' seconds while no input arrives, because xref
;; expects the answer at once.  `vowls-find-references' does not wait:
;; it shows the list buffer at once with a searching message, keeps the
;; source window selected, and fills the list when the answers arrive.
;; The request is sent again when the server drops it because the
;; document changed, and cancelled when the list buffer is killed.
;; Reading the lines of the results is done file by file between other
;; work, so a long list does not stop Emacs.

;;; Code:

(require 'cl-lib)
(require 'xref)
(require 'vowls-route)

(defcustom vowls-xref-wait 1.0
  "Seconds `xref-find-definitions' waits for the servers while no input arrives."
  :type 'number
  :group 'vowls)

(defcustom vowls-references-select nil
  "Non-nil means select the window of the references list.
When nil, the source window stays selected so typing goes on while
the servers search."
  :type 'boolean
  :group 'vowls)

(defvar vowls-references-functions nil
  "Abnormal hook called with (XREFS DONE) when references are shown.
DONE is non-nil when every server has answered.")

(defun vowls--location-parts (location)
  "Return (URI . RANGE) of the LSP LOCATION or LocationLink."
  (if (plist-member location :targetUri)
      (cons (plist-get location :targetUri)
            (or (plist-get location :targetSelectionRange) (plist-get location :targetRange)))
    (cons (plist-get location :uri) (plist-get location :range))))

(defun vowls--line-text (line)
  "Return the text of the zero-based LINE of the current buffer."
  (save-excursion
    (goto-char (point-min))
    (forward-line line)
    (buffer-substring-no-properties (line-beginning-position) (line-end-position))))

(defun vowls--insert-lines (lines)
  "Insert LINES, a list of (LINE . TEXT) in order, at their places."
  (let ((current 0))
    (pcase-dolist (`(,line . ,text) lines)
      (insert (make-string (- line current) ?\n) text)
      (setq current line))))

(defun vowls--xrefs-in-file (file entries &optional lines)
  "Return the xrefs of ENTRIES, a list of (LOCATION . SERVER) all in FILE.
LINES is the list of (LINE . TEXT) read from a remote FILE."
  (let ((buffer (vowls--file-buffer file)))
    (cl-flet ((make ()
                (mapcar
                 (pcase-lambda (`(,location . ,server))
                   (let* ((range (cdr (vowls--location-parts location)))
                          (start (plist-get range :start))
                          (line (plist-get start :line))
                          (beg (vowls-lsp-to-pos start server))
                          (end (vowls-lsp-to-pos (plist-get range :end) server))
                          (column (save-excursion (goto-char beg) (- beg (line-beginning-position))))
                          (summary (vowls--line-text line))
                          (len (max 0 (min (- end beg) (- (length summary) column)))))
                     (when (> len 0)
                       (add-face-text-property column (+ column len) 'xref-match t summary))
                     (xref-make-match summary (xref-make-file-location file (1+ line) column) len)))
                 entries)))
      (if buffer
          (with-current-buffer buffer (save-restriction (widen) (make)))
        (with-temp-buffer
          (cond ((file-remote-p file) (vowls--insert-lines lines))
                ((file-readable-p file) (insert-file-contents file)))
          (make))))))

(defun vowls--group-locations (results)
  "Return an alist of (FILE (LOCATION SERVER) ...) of the RESULTS.
RESULTS is a list of (SERVER . LOCATIONS).  Duplicates are removed."
  (let ((files nil) (seen (make-hash-table :test #'equal)))
    (dolist (result results)
      (let ((server (car result)) (locations (cdr result)))
        (dolist (location (cond ((null locations) nil)
                                ((and (listp locations) (keywordp (car locations))) (list locations))
                                (t (append locations nil))))
          (let* ((parts (vowls--location-parts location))
                 (file (vowls-uri-to-path (car parts) server))
                 (key (and file
                           (list file
                                 (plist-get (plist-get (cdr parts) :start) :line)
                                 (plist-get (plist-get (cdr parts) :start) :character)))))
            (when (and file (not (gethash key seen)))
              (puthash key t seen)
              (let ((cell (assoc file files)))
                (if cell
                    (push (cons location server) (cdr cell))
                  (push (list file (cons location server)) files))))))))
    (mapcar (lambda (f) (cons (car f) (nreverse (cdr f)))) (nreverse files))))

(defun vowls--unvisited-remote-groups (groups)
  "Return the GROUPS whose file is remote and not visited."
  (cl-remove-if-not (lambda (group)
                      (and (file-remote-p (car group)) (not (vowls--file-buffer (car group)))))
                    groups))

(defun vowls--read-remote-groups (groups)
  "Return a vow for an alist of (FILE . LINES) of the remote files in GROUPS."
  (vow-then
   (vow-all
    (mapcar (lambda (host)
              (vowls--remote-lines
               (mapcar (pcase-lambda (`(,file . ,entries))
                         (cons file
                               (cl-loop for (location . _) in entries
                                        for range = (cdr (vowls--location-parts location))
                                        collect (plist-get (plist-get range :start) :line)
                                        collect (plist-get (plist-get range :end) :line))))
                       (cdr host))))
            (seq-group-by (lambda (group) (file-remote-p (car group))) groups)))
   (lambda (answers) (apply #'append (append answers nil)))))

(defun vowls--xrefs-soon (results name)
  "Return a vow for the xrefs of RESULTS of NAME, fulfilled at once if local."
  (let ((groups (vowls--group-locations results)))
    (if (vowls--unvisited-remote-groups groups)
        (vowls--xrefs-async results name)
      (vow-resolved (cl-loop for (file . entries) in groups
                             nconc (vowls--xrefs-in-file file entries))))))

(vow-defun vowls--xrefs-async (results _name)
  "Return a vow for the xrefs of RESULTS.
The files are read one at a time, letting other work run in between."
  (let* ((groups (vowls--group-locations results))
         (remote (vowls--unvisited-remote-groups groups))
         (lines (and remote (vow-await (vowls--read-remote-groups remote))))
         (xrefs nil))
    (dolist (group groups)
      (setq xrefs (nconc xrefs (vowls--xrefs-in-file (car group) (cdr group)
                                                     (cdr (assoc (car group) lines)))))
      (vow-await (vow-delay 0)))
    xrefs))

(defun vowls--flush-server-buffers (servers)
  "Send pending changes in all live buffers open on SERVERS."
  (dolist (buffer (delete-dups
                   (cl-loop for server in servers
                            append (copy-sequence (vowls-server-buffers server)))))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when vowls--pending-changes
          (vowls-send-changes))))))

(vow-defun vowls--request-all (feature method params-function &optional token)
  "Ask every server for FEATURE with METHOD and return a vow for the answers.
PARAMS-FUNCTION is called with each server and returns the params.
The vow is fulfilled with a list of (SERVER . RESULT) of the servers
that answered.  A request the server dropped because the document
changed is sent again.  TOKEN cancels the requests."
  (let ((buffer (current-buffer))
        (marker (point-marker))
        (servers (vowls-servers-for feature)))
    (vowls--flush-server-buffers servers)
    (unwind-protect
        (condition-case _err
            (cl-loop
             for result in
             (vow-await
              (vow-all-settled
               (mapcar (lambda (server)
                         (vowls--request-retrying server method
                                                  (lambda ()
                                                    (unless (buffer-live-p buffer)
                                                      (signal 'vowls-cancelled (list method)))
                                                    (vowls--flush-server-buffers (list server))
                                                    (with-current-buffer buffer
                                                      (save-excursion
                                                        (goto-char marker)
                                                        (funcall params-function server))))
                                                  token))
                       servers)))
             for server in servers
             when (eq (plist-get result :status) 'fulfilled)
             collect (cons server (plist-get result :value)))
          (vow-buffer-killed nil))
      (set-marker marker nil))))

(defun vowls--request-retrying (server method params-function token)
  "Send METHOD to SERVER and send it again when the document changed under it.
PARAMS-FUNCTION returns the params of each attempt."
  (condition-case err
      (vow-catch (vowls-request server method (funcall params-function) :token token)
                 (lambda (reason)
                   (if (and (eq (car-safe reason) 'vowls-server-error)
                            (eql (nth 1 reason) vowls--content-modified)
                            (not (and token (vowls-token-cancelled token))))
                       (vowls--request-retrying server method params-function token)
                     (vow-rejected reason))))
    (error (vow-rejected err))))


;;; Xref backend

(defun vowls-xref-backend ()
  "Return the xref backend of vowls in buffers with servers."
  (and vowls--servers 'vowls))

(cl-defmethod xref-backend-identifier-at-point ((_backend (eql vowls)))
  "Return the symbol at point, keeping point in a text property."
  (let ((thing (or (thing-at-point 'symbol t) "")))
    (propertize thing 'vowls-point (point))))

(defun vowls--wait (vow seconds)
  "Return the value of VOW within SECONDS while no input arrives, or `timeout'.
Return `input' when input arrived first."
  (condition-case nil
      (vow-wait-while-no-input vow seconds)
    (vow-timeout 'timeout)
    (vow-interrupted 'input)))

(defun vowls--xref-at (identifier feature method)
  "Return the xrefs of IDENTIFIER for FEATURE with METHOD, waiting a little."
  (let* ((pos (and (> (length identifier) 0)
                   (get-text-property 0 'vowls-point identifier)))
         (token (vowls-token-create))
         (vow (save-excursion
                (when (and (integer-or-marker-p pos)
                           (<= (point-min) pos (point-max)))
                  (goto-char pos))
                (vowls--request-all
                 feature method
                 (lambda (server)
                   (if (eq feature :references)
                       (append (vowls-position-params server) '(:context (:includeDeclaration t)))
                     (vowls-position-params server)))
                 token)))
         (shown (vow-then vow (lambda (r) (vowls--xrefs-soon r identifier))))
         (xrefs (vowls--wait shown vowls-xref-wait)))
    (pcase xrefs
      ('input (vowls-token-cancel token) nil)
      ('timeout
       (vowls-ignore-cancelled
        (vow-then shown
                  (lambda (xrefs)
                    (if xrefs
                        (save-selected-window (xref-show-xrefs (lambda () xrefs) nil))
                      (message "[vowls] No results for %s" identifier)))))
       (user-error "[vowls] Still searching for %s; the results will be shown" identifier))
      (_ xrefs))))

(cl-defmethod xref-backend-definitions ((_backend (eql vowls)) identifier)
  "Return the definitions of IDENTIFIER."
  (vowls--xref-at identifier :definition :textDocument/definition))

(cl-defmethod xref-backend-references ((_backend (eql vowls)) identifier)
  "Return the references of IDENTIFIER."
  (vowls--xref-at identifier :references :textDocument/references))

(cl-defmethod xref-backend-identifier-completion-table ((_backend (eql vowls)))
  "Return no table: identifiers are taken at point."
  nil)

(cl-defmethod xref-backend-apropos ((_backend (eql vowls)) pattern)
  "Return the workspace symbols matching PATTERN."
  (let ((xrefs
         (vowls--wait
          (vow-then (vowls--request-all :workspace-symbol :workspace/symbol
                                        (lambda (_) (list :query pattern)))
                    (lambda (results)
                      (vowls--xrefs-soon
                       (mapcar (lambda (r)
                                 (cons (car r) (mapcar (lambda (sym) (plist-get sym :location))
                                                       (append (cdr r) nil))))
                               results)
                       pattern)))
          vowls-xref-wait)))
    (and (consp xrefs) xrefs)))

(defun vowls--define-location-command (name feature method doc)
  "Define the command NAME that jumps with FEATURE and METHOD, described by DOC."
  (defalias name
    (lambda ()
      (interactive)
      (let ((xrefs (vowls--xref-at (xref-backend-identifier-at-point 'vowls) feature method)))
        (if xrefs
            (xref-show-xrefs (lambda () xrefs) nil)
          (user-error "[vowls] Nothing found"))))
    doc))

(vowls--define-location-command 'vowls-find-type-definition :type-definition
                                :textDocument/typeDefinition
                                "Show the type definition of the symbol at point.")
(vowls--define-location-command 'vowls-find-implementation :implementation
                                :textDocument/implementation
                                "Show the implementations of the symbol at point.")
(vowls--define-location-command 'vowls-find-declaration :declaration
                                :textDocument/declaration
                                "Show the declaration of the symbol at point.")


;;; References without waiting

(defvar-local vowls--references-token nil
  "Token of the references request the list buffer shows.")

(defun vowls--references-buffer-killed ()
  "Cancel the request of the references list being killed."
  (vowls-token-cancel vowls--references-token))

(defvar vowls--references-generation 0
  "Number of reference searches started.")

(defun vowls--track-references (buffer token)
  "Cancel the reference search TOKEN when BUFFER is killed."
  (with-current-buffer buffer
    (setq vowls--references-token token)
    (add-hook 'kill-buffer-hook #'vowls--references-buffer-killed nil t)))

(defun vowls--show-references (xrefs done token)
  "Show XREFS from TOKEN; DONE is non-nil when all servers answered."
  (let ((fetcher (lambda () xrefs)))
    (if vowls-references-select
        (xref-show-xrefs fetcher nil)
      (save-selected-window
        (funcall xref-show-xrefs-function fetcher
                 `((window . ,(selected-window)) (display-action) (auto-jump)))))
    (when-let* ((buffer (get-buffer xref-buffer-name)))
      (vowls--track-references buffer token))
    (run-hook-with-args 'vowls-references-functions xrefs done)))

(defun vowls--references-placeholder (name token)
  "Show the references list with a searching message for NAME.
Killing the list buffer cancels TOKEN."
  (let ((buffer (get-buffer-create xref-buffer-name)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (xref--xref-buffer-mode)
        (insert (propertize (format "Searching the references of %s...\n" name)
                            'face 'shadow))))
    (vowls--track-references buffer token)
    (if vowls-references-select
        (pop-to-buffer buffer)
      (display-buffer buffer))))

(defun vowls-find-references ()
  "List the references of the symbol at point without waiting for them.
The list opens at once and fills when the servers answer, while
typing goes on in the source buffer.  Servers that send partial
results add them to the list as they come."
  (interactive)
  (unless (vowls-servers-for :references)
    (user-error "[vowls] No server finds references here"))
  (when-let* ((buffer (get-buffer xref-buffer-name)))
    (vowls-token-cancel (buffer-local-value 'vowls--references-token buffer)))
  (let* ((name (or (thing-at-point 'symbol t) ""))
         (token (vowls-token-create))
         (generation (cl-incf vowls--references-generation))
         partial render-timer finished)
    (cl-labels ((current-p ()
                  (and (= generation vowls--references-generation)
                       (not (vowls-token-cancelled token))))
                (render-partial ()
                  (setq render-timer nil)
                  (when (and (current-p) (not finished))
                    (vowls-ignore-cancelled
                     (vow-then (vowls--xrefs-async (reverse partial) name)
                               (lambda (xrefs)
                                 (when (and (current-p) (not finished))
                                   (vowls--show-references xrefs nil token))))))))
      (let* ((partial-token
              (vowls-partial-result-token
               (lambda (server value)
                 (when (and (current-p) (not finished))
                   (push (cons server value) partial)
                   (unless render-timer
                     (setq render-timer (run-at-time 0.3 nil #'render-partial)))))))
             (vow (vowls--request-all
                   :references :textDocument/references
                   (lambda (server)
                     (append (vowls-position-params server)
                             (list :context '(:includeDeclaration t)
                                   :partialResultToken partial-token)))
                   token)))
        (vowls--references-placeholder name token)
        (vowls-ignore-cancelled
         (vow-finally
          (vow-then
           (vow-then vow
                     (lambda (results)
                       (setq finished t)
                       (when (current-p)
                         (vowls--xrefs-async (append (reverse partial) results) name))))
           (lambda (xrefs)
             (when (current-p)
               (if xrefs
                   (vowls--show-references xrefs t token)
                 (when-let* ((buffer (get-buffer xref-buffer-name)))
                   (with-current-buffer buffer
                     (let ((inhibit-read-only t))
                       (erase-buffer)
                       (insert (format "No references of %s\n" name)))))
                 (run-hook-with-args 'vowls-references-functions nil t)))))
          (lambda ()
            (when render-timer (cancel-timer render-timer))
            (vowls-forget-partial-result-token partial-token))))))))



;;; Workspace symbols

(defvar vowls--workspace-symbol-state nil
  "(QUERY TOKEN . CANDIDATES) of the workspace symbol search in the minibuffer.")

(defun vowls--workspace-symbol-label (sym server)
  "Return NAME  CONTAINER  FILE:LINE of the workspace symbol SYM of SERVER."
  (let* ((location (plist-get sym :location))
         (uri (plist-get location :uri))
         (path (and uri (vowls-uri-to-path uri server)))
         (line (plist-get (plist-get (plist-get location :range) :start) :line))
         (container (plist-get sym :containerName)))
    (string-join
     (delq nil (list (plist-get sym :name)
                     (and (stringp container) (not (string-empty-p container)) container)
                     (and uri
                          (concat (if path
                                      (file-relative-name
                                       path (project-root (vowls-server-project server)))
                                    uri)
                                  (and line (format ":%d" (1+ line)))))))
     "  ")))

(defun vowls--workspace-symbol-candidates (results)
  "Return the candidates of the workspace symbol RESULTS, one distinct string each."
  (let ((seen (make-hash-table :test #'equal)))
    (cl-loop for (server . symbols) in results
             nconc (cl-loop for sym across (or symbols [])
                            collect (let* ((label (vowls--workspace-symbol-label sym server))
                                           (count (puthash label (1+ (gethash label seen 0)) seen)))
                                      (propertize (if (> count 1) (format "%s <%d>" label count) label)
                                                  'vowls-symbol sym 'vowls-server server))))))

(defun vowls--workspace-symbol-table (buffer)
  "Return a completion table of the workspace symbols of the servers of BUFFER."
  (lambda (string pred action)
    (if (eq action 'metadata)
        '(metadata (category . vowls-symbol))
      (pcase-let ((`(,query ,token . ,candidates) vowls--workspace-symbol-state))
        (unless (equal query string)
          (vowls-token-cancel token)
          (let ((new (vowls-token-create)))
            (setq vowls--workspace-symbol-state (cons string (cons new candidates)))
            (with-current-buffer buffer
              (vowls-ignore-cancelled
               (vow-then (vowls--request-all :workspace-symbol :workspace/symbol
                                             (lambda (_) (list :query string)) new)
                         (lambda (results)
                           (when (eq (cadr vowls--workspace-symbol-state) new)
                             (setcdr (cdr vowls--workspace-symbol-state)
                                     (vowls--workspace-symbol-candidates results))
                             (vowls--refresh-minibuffer))))))))
        (complete-with-action action (cddr vowls--workspace-symbol-state) "" pred)))))

(declare-function vertico--exhibit "vertico")
(declare-function icomplete-exhibit "icomplete")

(defun vowls--refresh-minibuffer ()
  "Redraw the completions of the active minibuffer."
  (when-let* ((window (active-minibuffer-window)))
    (with-selected-window window
      (cond ((and (bound-and-true-p vertico-mode) (fboundp 'vertico--exhibit))
             (funcall #'vertico--exhibit))
            ((and (bound-and-true-p icomplete-mode) (fboundp 'icomplete-exhibit))
             (funcall #'icomplete-exhibit))))))

(defun vowls-workspace-symbol ()
  "Jump to a symbol of the workspace, asking the servers as the input changes."
  (interactive)
  (let* ((vowls--workspace-symbol-state nil)
         (choice (completing-read "Symbol: " (vowls--workspace-symbol-table (current-buffer))))
         (candidate (or (car (member choice (cddr vowls--workspace-symbol-state))) choice))
         (sym (get-text-property 0 'vowls-symbol candidate))
         (server (get-text-property 0 'vowls-server candidate)))
    (unless sym (user-error "[vowls] No such symbol: %s" choice))
    (vowls-ignore-cancelled
     (vow-then (vowls--xrefs-soon (list (cons server (list (plist-get sym :location))))
                                  (plist-get sym :name))
               (lambda (xrefs) (xref-show-xrefs (lambda () xrefs) nil))))))

(defun vowls--xref-setup ()
  "Use the vowls xref backend in the current buffer."
  (add-hook 'xref-backend-functions #'vowls-xref-backend nil t))

(defun vowls--xref-teardown ()
  "Stop using the vowls xref backend in the current buffer."
  (remove-hook 'xref-backend-functions #'vowls-xref-backend t))

(provide 'vowls-xref)

;;; vowls-xref.el ends here
