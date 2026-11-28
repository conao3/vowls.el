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

(defun vowls--xrefs-in-file (file entries)
  "Return the xrefs of ENTRIES, a list of (LOCATION . SERVER) all in FILE."
  (let ((buffer (find-buffer-visiting file)))
    (cl-flet ((make ()
                (mapcar
                 (pcase-lambda (`(,location . ,server))
                   (let* ((range (cdr (vowls--location-parts location)))
                          (start (plist-get range :start))
                          (line (plist-get start :line))
                          (beg (vowls-lsp-to-pos start server))
                          (end (vowls-lsp-to-pos (plist-get range :end) server))
                          (column (save-excursion (goto-char beg) (current-column)))
                          (summary (vowls--line-text line))
                          (len (max 0 (min (- end beg) (- (length summary) column)))))
                     (when (> len 0)
                       (add-face-text-property column (+ column len) 'xref-match t summary))
                     (xref-make-match summary (xref-make-file-location file (1+ line) column) len)))
                 entries)))
      (if buffer
          (with-current-buffer buffer (save-restriction (widen) (make)))
        (with-temp-buffer
          (when (file-readable-p file)
            (insert-file-contents file))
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
                 (key (list (car parts) (plist-get (plist-get (cdr parts) :start) :line)
                            (plist-get (plist-get (cdr parts) :start) :character))))
            (unless (gethash key seen)
              (puthash key t seen)
              (let* ((file (vowls-uri-to-path (car parts)))
                     (cell (assoc file files)))
                (if cell
                    (push (cons location server) (cdr cell))
                  (push (list file (cons location server)) files))))))))
    (mapcar (lambda (f) (cons (car f) (nreverse (cdr f)))) (nreverse files))))

(defun vowls--xrefs-sync (results _name)
  "Return the xrefs of RESULTS, reading the files at once."
  (cl-loop for (file . entries) in (vowls--group-locations results)
           nconc (vowls--xrefs-in-file file entries)))

(vow-defun vowls--xrefs-async (results _name)
  "Return a vow for the xrefs of RESULTS.
The files are read one at a time, letting other work run in between."
  (let ((xrefs nil))
    (dolist (group (vowls--group-locations results))
      (setq xrefs (nconc xrefs (vowls--xrefs-in-file (car group) (cdr group))))
      (vow-await (vow-delay 0)))
    xrefs))

(defun vowls--request-all (feature method params-function &optional token)
  "Ask every server for FEATURE with METHOD and return a vow for the answers.
PARAMS-FUNCTION is called with each server and returns the params.
The vow is fulfilled with a list of (SERVER . RESULT) of the servers
that answered.  A request the server dropped because the document
changed is sent again.  TOKEN cancels the requests."
  (let ((buffer (current-buffer))
        (marker (point-marker)))
    (vow-then
     (vow-all-settled
      (mapcar (lambda (server)
                (vowls--request-retrying server method
                                         (lambda ()
                                           (with-current-buffer buffer
                                             (save-excursion
                                               (goto-char marker)
                                               (funcall params-function server))))
                                         token))
              (vowls-servers-for feature)))
     (lambda (settled)
       (set-marker marker nil)
       (let ((servers (vowls-servers-for feature)) (answers nil))
         (cl-loop for s in settled for server in servers
                  when (eq (plist-get s :status) 'fulfilled)
                  do (push (cons server (plist-get s :value)) answers))
         (nreverse answers))))))

(defun vowls--request-retrying (server method params-function token)
  "Send METHOD to SERVER and send it again when the document changed under it.
PARAMS-FUNCTION returns the params of each attempt."
  (vow-catch (vowls-request server method (funcall params-function) :token token)
             (lambda (reason)
               (if (and (eq (car-safe reason) 'vowls-server-error)
                        (eql (nth 1 reason) vowls--content-modified)
                        (not (and token (vowls-token-cancelled token))))
                   (vowls--request-retrying server method params-function token)
                 (vow-rejected reason)))))


;;; Xref backend

(defun vowls-xref-backend ()
  "Return the xref backend of vowls in buffers with servers."
  (and vowls--servers 'vowls))

(cl-defmethod xref-backend-identifier-at-point ((_backend (eql vowls)))
  "Return the symbol at point, keeping point in a text property."
  (let ((thing (or (thing-at-point 'symbol t) "")))
    (propertize thing 'vowls-point (point-marker))))

(defun vowls--wait (vow seconds)
  "Return the value of VOW within SECONDS while no input arrives, or `timeout'.
Return `input' when input arrived first."
  (let ((result
         (while-no-input
           (condition-case nil
               (vow-wait vow seconds)
             (vow-timeout 'timeout)))))
    (if (eq result t) 'input result)))

(defun vowls--xref-at (identifier feature method)
  "Return the xrefs of IDENTIFIER for FEATURE with METHOD, waiting a little."
  (let* ((marker (get-text-property 0 'vowls-point identifier))
         (token (vowls-token-create))
         (vow (save-excursion
                (when marker (goto-char marker))
                (vowls--request-all
                 feature method
                 (lambda (server)
                   (if (eq feature :references)
                       (append (vowls-position-params server) '(:context (:includeDeclaration t)))
                     (vowls-position-params server)))
                 token)))
         (results (vowls--wait vow vowls-xref-wait)))
    (pcase results
      ('input (vowls-token-cancel token) nil)
      ('timeout
       (vowls-ignore-cancelled
        (vow-then (vow-then vow (lambda (r) (vowls--xrefs-async r identifier)))
                  (lambda (xrefs)
                    (if xrefs
                        (save-selected-window (xref-show-xrefs (lambda () xrefs) nil))
                      (message "[vowls] No results for %s" identifier)))))
       (user-error "[vowls] Still searching for %s; the results will be shown" identifier))
      (_ (vowls--xrefs-sync results identifier)))))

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
  (let ((results (vowls--wait (vowls--request-all :workspace-symbol :workspace/symbol
                                                  (lambda (_) (list :query pattern)))
                              vowls-xref-wait)))
    (when (consp results)
      (vowls--xrefs-sync
       (mapcar (lambda (r)
                 (cons (car r) (mapcar (lambda (sym) (plist-get sym :location))
                                       (append (cdr r) nil))))
               results)
       pattern))))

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

(defun vowls--show-references (xrefs done)
  "Show XREFS in the references list; DONE is non-nil when all servers answered."
  (let ((fetcher (lambda () xrefs)))
    (if vowls-references-select
        (xref-show-xrefs fetcher nil)
      (save-selected-window
        (funcall xref-show-xrefs-function fetcher
                 `((window . ,(selected-window)) (display-action) (auto-jump)))))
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
                            'face 'shadow)))
      (setq vowls--references-token token)
      (add-hook 'kill-buffer-hook #'vowls--references-buffer-killed nil t))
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
  (let* ((name (or (thing-at-point 'symbol t) ""))
         (token (vowls-token-create))
         (partial nil)
         (render-timer nil)
         (partial-token
          (vowls-partial-result-token
           (lambda (server value)
             (push (cons server value) partial)
             (unless (or render-timer (vowls-token-cancelled token))
               (setq render-timer
                     (run-at-time
                      0.3 nil
                      (lambda ()
                        (setq render-timer nil)
                        (unless (vowls-token-cancelled token)
                          (vowls-ignore-cancelled
                           (vow-then (vowls--xrefs-async (reverse partial) name)
                                     (lambda (xrefs)
                                       (unless (vowls-token-cancelled token)
                                         (vowls--show-references xrefs nil)))))))))))))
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
      (vow-then (vow-then vow (lambda (results)
                                (vowls--xrefs-async (append (reverse partial) results) name)))
                (lambda (xrefs)
                  (when render-timer (cancel-timer render-timer))
                  (unless (vowls-token-cancelled token)
                    (if xrefs
                        (vowls--show-references xrefs t)
                      (when-let* ((buffer (get-buffer xref-buffer-name)))
                        (with-current-buffer buffer
                          (let ((inhibit-read-only t))
                            (erase-buffer)
                            (insert (format "No references of %s\n" name)))))
                      (run-hook-with-args 'vowls-references-functions nil t)))))
      (lambda () (vowls-forget-partial-result-token partial-token))))))


;;; Workspace symbols

(defvar vowls--workspace-symbol-state nil
  "(QUERY TOKEN . CANDIDATES) of the workspace symbol search in the minibuffer.")

(defun vowls--workspace-symbol-candidates (results)
  "Return the candidates of the workspace symbol RESULTS."
  (cl-loop for (server . symbols) in results
           nconc (cl-loop for sym across (or symbols [])
                          collect (propertize (plist-get sym :name)
                                              'vowls-symbol sym 'vowls-server server))))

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

(defun vowls--refresh-minibuffer ()
  "Redraw the completions of the active minibuffer."
  (when-let* ((window (active-minibuffer-window)))
    (with-selected-window window
      (cond ((and (bound-and-true-p vertico-mode) (fboundp 'vertico--exhibit))
             (funcall 'vertico--exhibit))
            ((and (bound-and-true-p icomplete-mode) (fboundp 'icomplete-exhibit))
             (funcall 'icomplete-exhibit))))))

(defun vowls-workspace-symbol ()
  "Jump to a symbol of the workspace, asking the servers as the input changes."
  (interactive)
  (let* ((vowls--workspace-symbol-state nil)
         (choice (completing-read "Symbol: " (vowls--workspace-symbol-table (current-buffer))))
         (sym (get-text-property 0 'vowls-symbol
                                 (or (car (member choice (cddr vowls--workspace-symbol-state)))
                                     choice)))
         (server (get-text-property 0 'vowls-server
                                    (or (car (member choice (cddr vowls--workspace-symbol-state)))
                                        choice))))
    (unless sym (user-error "[vowls] No such symbol: %s" choice))
    (let ((xrefs (vowls--xrefs-sync (list (cons server (list (plist-get sym :location)))) choice)))
      (xref-show-xrefs (lambda () xrefs) nil))))

(defun vowls--xref-setup ()
  "Use the vowls xref backend in the current buffer."
  (add-hook 'xref-backend-functions #'vowls-xref-backend nil t))

(defun vowls--xref-teardown ()
  "Stop using the vowls xref backend in the current buffer."
  (remove-hook 'xref-backend-functions #'vowls-xref-backend t))

(provide 'vowls-xref)

;;; vowls-xref.el ends here
