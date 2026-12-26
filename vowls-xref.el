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
;; expects the answer at once.  When only some of the servers have
;; answered by then, their definitions are shown and the other requests
;; are cancelled.  `vowls-find-references' does not wait:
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
  "Seconds `xref-find-definitions' waits for the servers while no input arrives.
After that, it uses the definitions of the servers that answered."
  :type 'number
  :group 'vowls
  :package-version '(vowls . "0.2.0"))

(defcustom vowls-merge-timeout 30
  "Seconds to wait for each server when the answers of several are merged.
A server that takes longer is left out of definitions, code actions
and workspace symbols.  Nil waits without a limit.  References have
no limit, because their list opens before the answers arrive."
  :type '(choice (const :tag "No limit" nil) number)
  :group 'vowls
  :package-version '(vowls . "0.3.0"))

(defcustom vowls-references-select nil
  "Non-nil means select the window of the references list.
When nil, the source window stays selected so typing goes on while
the servers search."
  :type 'boolean
  :group 'vowls
  :package-version '(vowls . "0.2.0"))

(defvar vowls-references-functions nil
  "Abnormal hook called with (XREFS DONE) when references are shown.
DONE is non-nil when every server has answered.")

(defconst vowls--zero-range
  '(:start (:line 0 :character 0) :end (:line 0 :character 0))
  "Fallback LSP range used when a symbol location omits `:range'.")

(defun vowls--location-parts (location)
  "Return (URI . RANGE) of the LSP LOCATION or LocationLink."
  (if (plist-member location :targetUri)
      (cons (plist-get location :targetUri)
            (or (plist-get location :targetSelectionRange)
                (plist-get location :targetRange)
                vowls--zero-range))
    (cons (plist-get location :uri)
          (or (plist-get location :range) vowls--zero-range))))

(defun vowls--normalize-file (file)
  "Return FILE normalized without contacting a remote host.
Return a URI untouched."
  (cond
   ((or (null file) (vowls--uri-p file)) file)
   ((file-remote-p file)
    (concat (file-remote-p file) (expand-file-name (file-local-name file) "/")))
   (t (expand-file-name file))))

(defun vowls--location-file (uri server &optional cache)
  "Return the normalized file of URI from SERVER, or nil if Emacs cannot open it.
Remember the project of SERVER for non-file URIs, and report a scheme
without a file name handler once per CACHE."
  (let ((file (vowls--normalize-file (vowls-uri-to-path uri server))))
    (cond
     ((not (vowls--uri-p file)) file)
     ((vowls--uri-openable-p file)
      (when server
        (puthash file (vowls-server-project server) vowls--uri-projects))
      file)
     (t
      (let ((key (cons 'unopenable (substring file 0 (string-search ":" file)))))
        (unless (and cache (gethash key cache))
          (when cache (puthash key t cache))
          (message "[vowls] No file name handler opens %s" file)))
      nil))))

(defun vowls--file-text (file &optional cache)
  "Return the text of the local FILE, or nil if it cannot be read.
CACHE, when non-nil, keeps the result."
  (let ((text (and cache (gethash file cache))))
    (unless text
      (setq text
            (or (ignore-errors
                  (let ((default-directory "/"))
                    (and (not (file-remote-p file))
                         (file-readable-p file)
                         (with-temp-buffer
                           ;; A file name handler may make the buffer visit
                           ;; FILE and rename it, even without VISIT.
                           (unwind-protect
                               (progn (insert-file-contents file)
                                      (buffer-string))
                             (setq buffer-file-name nil)
                             (set-buffer-modified-p nil))))))
                'unreadable))
      (when cache (puthash file text cache)))
    (and (stringp text) text)))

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

(defvar vowls--local-file-cache nil
  "Optional hash table caching unvisited local file texts within one search.")

(defvar vowls--on-request-retry nil
  "Optional callback invoked with SERVER before a ContentModified retry.")

(defun vowls--lsp-line-column (pos server)
  "Return (LINE . CHAR-COLUMN) of LSP POS for SERVER in the current buffer."
  (let* ((line (max 0 (or (plist-get pos :line) 0)))
         (beg (vowls-lsp-to-pos pos server))
         (col (save-excursion
                (goto-char beg)
                (- beg (line-beginning-position)))))
    (cons line col)))

(defun vowls--xrefs-in-file (file entries &optional lines file-cache)
  "Return the xrefs of ENTRIES, a list of (LOCATION . SERVER) all in FILE.
LINES is the list of (LINE . TEXT) read from a remote FILE.
FILE-CACHE optionally caches unvisited local file contents within one search."
  (let ((buffer (vowls--file-buffer file))
        (cache (or file-cache vowls--local-file-cache))
        (seen-pos (make-hash-table :test #'equal)))
    (cl-flet ((make ()
                (delq
                 nil
                 (mapcar
                  (pcase-lambda (`(,location . ,server))
                    (let* ((range (cdr (vowls--location-parts location)))
                           (start (or (plist-get range :start) '(:line 0 :character 0)))
                           (finish (or (plist-get range :end) start))
                           (line (or (plist-get start :line) 0))
                           (beg (vowls-lsp-to-pos start server))
                           (column (save-excursion
                                     (goto-char beg)
                                     (- beg (line-beginning-position))))
                           (key (cons line column)))
                      (unless (gethash key seen-pos)
                        (puthash key t seen-pos)
                        (let* ((end (vowls-lsp-to-pos finish server))
                               (summary (vowls--line-text line))
                               (len (max 0 (min (- end beg) (- (length summary) column)))))
                          (when (> len 0)
                            (add-face-text-property column (+ column len) 'xref-match t summary))
                          (xref-make-match summary (xref-make-file-location file (1+ line) column) len)))))
                  entries))))
      (if buffer
          (with-current-buffer buffer (save-restriction (widen) (make)))
        (with-temp-buffer
          (if (vowls--file-remote file)
              (vowls--insert-lines lines)
            (insert (or (vowls--file-text file cache) "")))
          (make))))))

(defun vowls--group-locations (results &optional file-cache)
  "Return an alist of (FILE (LOCATION . SERVER) ...) of the RESULTS.
RESULTS is a list of (SERVER . LOCATIONS).  Duplicates are removed by
normalized file path and character position, caching unvisited local
files in FILE-CACHE when non-nil.  Locations Emacs cannot open are left out."
  (let ((files nil)
        (cache (or file-cache vowls--local-file-cache))
        (seen (make-hash-table :test #'equal))
        (visited (make-hash-table :test #'equal))
        (local-bufs (make-hash-table :test #'equal)))
    (unwind-protect
        (dolist (result results)
          (let ((server (car result)) (locations (cdr result)))
            (dolist (location (cond ((null locations) nil)
                                    ((and (listp locations) (keywordp (car locations))) (list locations))
                                    (t (append locations nil))))
              (let* ((parts (vowls--location-parts location))
                     (file (vowls--location-file (car parts) server cache))
                     (start (or (plist-get (cdr parts) :start) '(:line 0 :character 0)))
                     (key
                      (when file
                        (if-let* ((buffer
                                   (or (let ((buffer (gethash file visited 'unknown)))
                                         (if (eq buffer 'unknown)
                                             (puthash file (vowls--file-buffer file) visited)
                                           buffer))
                                       (gethash file local-bufs)
                                       (when-let* (((not (vowls--file-remote file)))
                                                   (text (vowls--file-text file cache))
                                                   (tmp (generate-new-buffer " *vowls-xref-tmp*")))
                                         (with-current-buffer tmp (insert text))
                                         (puthash file tmp local-bufs)))))
                            (with-current-buffer buffer
                              (cons file (vowls--lsp-line-column start server)))
                          (list file
                                (and server (vowls-server-position-encoding server))
                                (or (plist-get start :line) 0)
                                (or (plist-get start :character) 0))))))
                (when (and file (not (gethash key seen)))
                  (puthash key t seen)
                  (let ((cell (assoc file files)))
                    (if cell
                        (push (cons location server) (cdr cell))
                      (push (list file (cons location server)) files))))))))
      (maphash (lambda (_ buf)
                 (when (buffer-live-p buf) (kill-buffer buf)))
               local-bufs))
    (mapcar (lambda (f) (cons (car f) (nreverse (cdr f)))) (nreverse files))))

(defun vowls--unvisited-remote-groups (groups)
  "Return the GROUPS whose file is remote and not visited."
  (cl-remove-if-not (lambda (group)
                      (and (vowls--file-remote (car group)) (not (vowls--file-buffer (car group)))))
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
                                        for start = (or (plist-get range :start) '(:line 0 :character 0))
                                        for end = (or (plist-get range :end) start)
                                        collect (or (plist-get start :line) 0)
                                        collect (or (plist-get end :line) 0))))
                       (cdr host))))
            (seq-group-by (lambda (group) (file-remote-p (car group))) groups)))
   (lambda (answers) (apply #'append (append answers nil)))))

(defun vowls--xrefs-soon (results name &optional file-cache)
  "Return a vow for the xrefs of RESULTS of NAME, fulfilled at once if local.
FILE-CACHE optionally caches unvisited local file contents."
  (let* ((cache (or file-cache vowls--local-file-cache (make-hash-table :test #'equal)))
         (groups (vowls--group-locations results cache)))
    (if (vowls--unvisited-remote-groups groups)
        (let ((vowls--local-file-cache cache))
          (vowls--xrefs-async results name))
      (vow-resolved (cl-loop for (file . entries) in groups
                             nconc (vowls--xrefs-in-file file entries nil cache))))))

(vow-defun vowls--xrefs-async (results _name &optional file-cache)
  "Return a vow for the xrefs of RESULTS, caching local files in FILE-CACHE.
The files are read one at a time, letting other work run in between."
  (let* ((cache (or file-cache vowls--local-file-cache (make-hash-table :test #'equal)))
         (groups (vowls--group-locations results cache))
         (remote (vowls--unvisited-remote-groups groups))
         (lines (and remote (vow-await (vowls--read-remote-groups remote))))
         (xrefs nil))
    (dolist (group groups)
      (setq xrefs (nconc xrefs (vowls--xrefs-in-file (car group) (cdr group)
                                                     (cdr (assoc (car group) lines))
                                                     cache)))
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

(defconst vowls--max-content-modified-retries 3
  "Maximum number of retries when a server drops a request with ContentModified.")

(defun vowls--report-timeout (server reason)
  "Say that SERVER is left out when REASON, a rejection reason, is a timeout."
  (when (eq (car-safe reason) 'vowls-timeout)
    (message "[vowls] %s left out: %s" (vowls-server-name server) (vowls-error-message reason))))

(vow-defun vowls--request-all (feature method params-function &optional token timeout on-answer)
  "Ask every server for FEATURE with METHOD and return a vow for the answers.
PARAMS-FUNCTION is called with each server and returns the params.
The vow is fulfilled with a list of (SERVER . RESULT) of the servers
that answered.  A request the server dropped because the document
changed is sent again.  TOKEN cancels the requests, and a server that
does not answer within TIMEOUT seconds is left out.  ON-ANSWER is
called with each server and its result as soon as it answers."
  (let ((buffer (current-buffer))
        (deadline (and timeout (+ (float-time) timeout)))
        (marker (point-marker))
        (on-retry vowls--on-request-retry)
        (servers (vowls-servers-for feature)))
    (vowls--flush-server-buffers servers)
    (unwind-protect
        (condition-case _err
            (cl-loop
             for result in
             (vow-await
              (vow-all-settled
               (mapcar (lambda (server)
                         (vow-then
                          (vowls--request-retrying
                           buffer server method
                           (lambda ()
                             (unless (buffer-live-p buffer)
                               (signal 'vowls-cancelled (list method)))
                             (vowls--flush-server-buffers (list server))
                             (with-current-buffer buffer
                               (save-excursion
                                 (goto-char marker)
                                 (funcall params-function server))))
                           token on-retry nil deadline)
                          (lambda (result)
                            (when on-answer (funcall on-answer server result))
                            result)))
                       servers)))
             for server in servers
             do (vowls--report-timeout server (plist-get result :reason))
             when (eq (plist-get result :status) 'fulfilled)
             collect (cons server (plist-get result :value)))
          (vow-buffer-killed nil))
      (set-marker marker nil))))

(defun vowls--request-retrying (buffer server method params-function token
                                       &optional on-retry attempt deadline)
  "Send METHOD to SERVER in BUFFER, retrying up to 3 times on ContentModified.
PARAMS-FUNCTION returns the params of each attempt, cancelled by TOKEN.
ON-RETRY, when non-nil, is called with SERVER before retry ATTEMPT.
All attempts together time out at DEADLINE, a float time."
  (let ((tries (or attempt 0)))
    (if (not (buffer-live-p buffer))
        (vow-rejected (list 'vowls-cancelled method))
      (condition-case err
          (vow-catch
           (with-current-buffer buffer
             (vowls-request server method (funcall params-function) :token token
                            :timeout (and deadline (max 0 (- deadline (float-time))))))
           (lambda (reason)
             (if (and (< tries vowls--max-content-modified-retries)
                      (buffer-live-p buffer)
                      (eq (car-safe reason) 'vowls-server-error)
                      (eql (nth 1 reason) vowls--content-modified)
                      (not (and token (vowls-token-cancelled token))))
                 (vow-then
                  (vow-delay 0.02 nil token)
                  (lambda (_)
                    (if (or (not (buffer-live-p buffer))
                            (and token (vowls-token-cancelled token)))
                        (vow-rejected (list 'vowls-cancelled method))
                      (when on-retry (funcall on-retry server))
                      (vowls--request-retrying buffer server method params-function
                                               token on-retry (1+ tries) deadline))))
               (vow-rejected reason))))
        (error (vow-rejected err))))))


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

(defun vowls--partial-xrefs (answers identifier cache)
  "Return the xrefs of IDENTIFIER in ANSWERS, an alist of (SERVER . RESULT).
Return nil when there are none or they cannot be read in
`vowls-xref-wait' seconds, and `input' when input arrives before.
CACHE keeps the text of the files read."
  (let ((xrefs (vowls--wait
                (vowls--xrefs-soon
                 (cl-loop for server in vowls--servers
                          when (assq server answers) collect it)
                 identifier cache)
                vowls-xref-wait)))
    (unless (eq xrefs 'timeout) xrefs)))

(defun vowls--xref-at (identifier feature method)
  "Return the xrefs of IDENTIFIER for FEATURE with METHOD, waiting a little.
When only some servers answered in time, return the xrefs of those,
unless FEATURE is `:references', whose list would look complete."
  (let* ((pos (and (> (length identifier) 0)
                   (get-text-property 0 'vowls-point identifier)))
         (buffer (current-buffer))
         (window (selected-window))
         (window-buf (window-buffer window))
         (tick (buffer-chars-modified-tick))
         (token (vowls-token-create))
         (merge (not (eq feature :references)))
         (cache (make-hash-table :test #'equal))
         (answers nil)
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
                 token (and merge vowls-merge-timeout)
                 (and merge (lambda (server result) (push (cons server result) answers))))))
         (shown (vow-then vow (lambda (r) (vowls--xrefs-soon r identifier cache))))
         (handed-off nil)
         (xrefs (unwind-protect
                    (let ((res (vowls--wait shown vowls-xref-wait)))
                      (when (and (eq res 'timeout) answers)
                        (let ((partial (vowls--partial-xrefs answers identifier cache)))
                          (when partial
                            (setq res partial)
                            (unless (eq partial 'input)
                              (message "[vowls] Not waiting for the other servers")))))
                      (when (eq res 'timeout)
                        (setq handed-off t))
                      res)
                  (unless handed-off
                    (vowls-ignore-cancelled shown #'ignore)
                    (vowls-token-cancel token)))))
    (pcase xrefs
      ('input nil)
      ('timeout
       (vowls-ignore-cancelled
        (vow-then shown
                  (lambda (xrefs)
                    (when (and (buffer-live-p buffer)
                               (window-live-p window)
                               (eq (selected-window) window)
                               (eq (window-buffer window) window-buf)
                               (= (with-current-buffer buffer
                                    (buffer-chars-modified-tick))
                                  tick))
                      (if xrefs
                          (save-selected-window (xref-show-xrefs (lambda () xrefs) nil))
                        (message "[vowls] No results for %s" identifier))))))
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
  (let* ((token (vowls-token-create))
         (shown
          (vow-then (vowls--request-all :workspace-symbol :workspace/symbol
                                        (lambda (_) (list :query pattern))
                                        token vowls-merge-timeout)
                    (lambda (results)
                      (vowls--xrefs-soon
                       (mapcar (lambda (r)
                                 (cons (car r) (mapcar (lambda (sym) (plist-get sym :location))
                                                       (append (cdr r) nil))))
                               results)
                       pattern))))
         (xrefs (unwind-protect
                    (vowls--wait shown vowls-xref-wait)
                  (vowls-ignore-cancelled shown #'ignore)
                  (vowls-token-cancel token))))
    (and (consp xrefs) xrefs)))

(defmacro vowls--define-location-command (name feature method doc)
  "Define interactive command NAME jumping via FEATURE and METHOD with DOC."
  `(defun ,name ()
     ,doc
     (interactive)
     (let ((xrefs (vowls--xref-at (xref-backend-identifier-at-point 'vowls)
                                  ,feature ,method)))
       (if xrefs
           (xref-show-xrefs (lambda () xrefs) nil)
         (user-error "[vowls] Nothing found")))))

;;;###autoload (autoload 'vowls-find-type-definition "vowls-xref" "Show the type definition of the symbol at point." t)
(vowls--define-location-command vowls-find-type-definition :type-definition
                                :textDocument/typeDefinition
                                "Show the type definition of the symbol at point.")
;;;###autoload (autoload 'vowls-find-implementation "vowls-xref" "Show the implementations of the symbol at point." t)
(vowls--define-location-command vowls-find-implementation :implementation
                                :textDocument/implementation
                                "Show the implementations of the symbol at point.")
;;;###autoload (autoload 'vowls-find-declaration "vowls-xref" "Show the declaration of the symbol at point." t)
(vowls--define-location-command vowls-find-declaration :declaration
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
         (file-cache (make-hash-table :test #'equal))
         partial render-timer finished)
    (cl-labels ((current-p ()
                  (and (= generation vowls--references-generation)
                       (not (vowls-token-cancelled token))))
                (render-partial ()
                  (setq render-timer nil)
                  (when (and (current-p) (not finished))
                    (vowls-ignore-cancelled
                     (vow-then (let ((vowls--local-file-cache file-cache))
                                 (vowls--xrefs-async (reverse partial) name))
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
             (vow (let ((vowls--on-request-retry
                         (lambda (server)
                           (setq partial (assq-delete-all server partial)))))
                    (vowls--request-all
                     :references :textDocument/references
                     (lambda (server)
                       (append (vowls-position-params server)
                               (list :context '(:includeDeclaration t)
                                     :partialResultToken partial-token)))
                     token))))
        (vowls--references-placeholder name token)
        (vowls-ignore-cancelled
         (vow-finally
          (vow-then
           (vow-then vow
                     (lambda (results)
                       (setq finished t)
                       (when (current-p)
                         (let ((vowls--local-file-cache file-cache))
                           (vowls--xrefs-async (append (reverse partial) results) name)))))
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
            (clrhash file-cache)
            (vowls-forget-partial-result-token partial-token))))))))



;;; Workspace symbols

(add-to-list 'completion-category-defaults '(vowls-symbol (styles vowls-passthrough)))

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
                          (concat (if (and path (not (vowls--uri-p path)))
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
    (cond
     ((eq action 'metadata)
      '(metadata (category . vowls-symbol)))
     ((eq (car-safe action) 'boundaries)
      nil)
     ((memq action '(nil lambda))
      (complete-with-action action (cddr vowls--workspace-symbol-state) string pred))
     (t
      (let ((input (if-let* ((win (active-minibuffer-window)))
                       (with-current-buffer (window-buffer win)
                         (minibuffer-contents-no-properties))
                     string)))
        (pcase-let ((`(,query ,token . ,candidates) vowls--workspace-symbol-state))
          (unless (equal query input)
            (vowls-token-cancel token)
            (let ((new (vowls-token-create)))
              (setq vowls--workspace-symbol-state (cons input (cons new candidates)))
              (with-current-buffer buffer
                (vowls-ignore-cancelled
                 (vow-then (vowls--request-all :workspace-symbol :workspace/symbol
                                               (lambda (_) (list :query input))
                                               new vowls-merge-timeout)
                           (lambda (results)
                             (when (eq (cadr vowls--workspace-symbol-state) new)
                               (setcdr (cdr vowls--workspace-symbol-state)
                                       (vowls--workspace-symbol-candidates results))
                               (vowls--refresh-minibuffer))))))))
          (complete-with-action action (cddr vowls--workspace-symbol-state) "" pred)))))))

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
  (unless (vowls-servers-for :workspace-symbol)
    (user-error "[vowls] No server provides workspace symbols here"))
  (let* ((vowls--workspace-symbol-state nil)
         (choice (unwind-protect
                     (completing-read "Symbol: "
                                      (vowls--workspace-symbol-table (current-buffer)))
                   (vowls-token-cancel (cadr vowls--workspace-symbol-state))))
         (candidate (or (car (member choice (cddr vowls--workspace-symbol-state))) choice))
         (sym (and (> (length candidate) 0)
                   (get-text-property 0 'vowls-symbol candidate)))
         (server (and (> (length candidate) 0)
                      (get-text-property 0 'vowls-server candidate))))
    (unless sym (user-error "[vowls] No such symbol: %s" choice))
    (vowls-ignore-cancelled
     (vow-then (vowls--xrefs-soon (list (cons server (list (plist-get sym :location))))
                                  (plist-get sym :name))
               (lambda (xrefs) (xref-show-xrefs (lambda () xrefs) nil))))))

(defun vowls--item-prompt (function)
  "Call FUNCTION outside the vow queue so other requests can finish."
  (let ((buffer (current-buffer))
        (version vowls--version))
    (vow-new
     (lambda (resolve reject)
       (run-at-time
        0 nil
        (lambda ()
          (condition-case err
              (if (and (eq buffer (current-buffer)) (= version vowls--version))
                  (funcall resolve (funcall function))
                (funcall reject '(vowls-cancelled)))
            (quit (funcall reject '(vowls-cancelled)))
            (error (funcall reject err)))))))))

(defun vowls--item-label (item)
  "Describe a hierarchy ITEM, code lens or document link for completion."
  (let* ((range (or (plist-get item :selectionRange) (plist-get item :range)))
         (start (plist-get range :start)))
    (format "%d:%d  %s"
            (1+ (plist-get start :line)) (1+ (plist-get start :character))
            (or (plist-get item :name) (plist-get (plist-get item :command) :title)
                (plist-get item :tooltip) (plist-get item :target) "Resolve"))))

(vow-defun vowls--choose-item (feature method prompt &optional at-point)
  "Ask providers of FEATURE for METHOD and PROMPT for a server and item.
Include the position when AT-POINT is non-nil."
  (let* ((version vowls--version)
         (answers (vow-await
                   (vowls--request-all
                    feature method
                    (if at-point #'vowls-position-params
                      (lambda (_) (list :textDocument (vowls-text-document))))
                    nil vowls-merge-timeout)))
         (choices nil)
         (index 0))
    (dolist (answer answers)
      (let ((server (car answer)))
        (seq-doseq (item (cdr answer))
          (push (list (format "%d. %s  [%s]" (cl-incf index)
                              (vowls--item-label item) (vowls-server-name server))
                      server item)
                choices))))
    (unless choices (user-error "No results for %s" method))
    (unless (= version vowls--version) (signal 'vowls-cancelled (list method)))
    (if (and at-point (null (cdr choices)))
        (cdar choices)
      (setq choices (nreverse choices))
      (vow-await
       (vowls--item-prompt
        (lambda () (cdr (assoc (completing-read prompt choices nil t) choices))))))))

(vow-defun vowls--hierarchy (feature prepare method &optional key)
  "PREPARE a hierarchy for FEATURE and show METHOD results as xrefs.
KEY selects the related item in a call hierarchy edge."
  (let* ((choice (vow-await (vowls--choose-item feature prepare "Symbol: " t)))
         (server (car choice))
         (item (cadr choice))
         (edges (vow-await (vowls-request server method (list :item item)
                                         :timeout vowls-merge-timeout)))
         (locations
          (mapcar (lambda (edge)
                    (let ((target (if key (plist-get edge key) edge)))
                      (list :uri (plist-get target :uri)
                            :range (plist-get target :selectionRange))))
                  edges))
         (xrefs (vow-await (vowls--xrefs-soon (list (cons server locations))
                                              (plist-get item :name)))))
    (if xrefs (xref-show-xrefs (lambda () xrefs) nil)
      (message "No results for %s" method))))

(defun vowls-incoming-calls ()
  "Show callers of the symbol at point."
  (interactive)
  (vowls-ignore-cancelled
   (vowls--hierarchy :call-hierarchy :textDocument/prepareCallHierarchy
                     :callHierarchy/incomingCalls :from)))

(defun vowls-outgoing-calls ()
  "Show callees of the symbol at point."
  (interactive)
  (vowls-ignore-cancelled
   (vowls--hierarchy :call-hierarchy :textDocument/prepareCallHierarchy
                     :callHierarchy/outgoingCalls :to)))

(defun vowls-supertypes ()
  "Show direct supertypes of the type at point."
  (interactive)
  (vowls-ignore-cancelled
   (vowls--hierarchy :type-hierarchy :textDocument/prepareTypeHierarchy
                     :typeHierarchy/supertypes)))

(defun vowls-subtypes ()
  "Show direct subtypes of the type at point."
  (interactive)
  (vowls-ignore-cancelled
   (vowls--hierarchy :type-hierarchy :textDocument/prepareTypeHierarchy
                     :typeHierarchy/subtypes)))

(vow-defun vowls--resolve-item (feature method prompt property resolve)
  "Choose an item for FEATURE using METHOD and PROMPT.
Ask its provider to RESOLVE it if PROPERTY is absent."
  (let* ((version vowls--version)
         (choice (vow-await (vowls--choose-item feature method prompt)))
         (server (car choice))
         (item (cadr choice))
         (provider (alist-get feature vowls-feature-capabilities)))
    (when (and (not (plist-get item property))
               (vowls-server-capable server provider :resolveProvider))
      (setq item (vow-await (vowls-request server resolve item :timeout vowls-merge-timeout))))
    (unless (= version vowls--version) (signal 'vowls-cancelled (list method)))
    (unless (plist-get item property) (user-error "Missing %s for %s" property method))
    (cons server (plist-get item property))))

(defun vowls-code-lens ()
  "Choose a code lens in this document and confirm its command."
  (interactive)
  (vowls-ignore-cancelled
   (vow-then
    (vowls--resolve-item :code-lens :textDocument/codeLens "Code lens: "
                         :command :codeLens/resolve)
    (pcase-lambda (`(,server . ,command))
      (vowls--item-prompt
       (lambda ()
         (when (yes-or-no-p (format "Run %s (%s)? " (plist-get command :title)
                                    (plist-get command :command)))
           (vowls--execute-command server (plist-get command :command)
                                   (plist-get command :arguments)))))))))

(defun vowls-document-link ()
  "Choose a document link and open its file or web address."
  (interactive)
  (vowls-ignore-cancelled
   (vow-then
    (vowls--resolve-item :document-link :textDocument/documentLink "Document link: "
                         :target :documentLink/resolve)
    (pcase-lambda (`(,server . ,uri))
      (vowls--item-prompt
       (lambda ()
         (when (yes-or-no-p (format "Open %s? " uri))
           (cond ((string-match-p "\\`https?://" uri) (browse-url uri))
                 ((string-prefix-p "file://" uri)
                  (find-file (or (vowls-uri-to-path uri server)
                                 (user-error "Invalid file link: %s" uri))))
                 (t (user-error "Unsupported document link: %s" uri))))))))))

(defun vowls--xref-setup ()
  "Use the vowls xref backend in the current buffer."
  (add-hook 'xref-backend-functions #'vowls-xref-backend nil t))

(defun vowls--xref-teardown ()
  "Stop using the vowls xref backend in the current buffer."
  (remove-hook 'xref-backend-functions #'vowls-xref-backend t))

(provide 'vowls-xref)

;;; vowls-xref.el ends here
