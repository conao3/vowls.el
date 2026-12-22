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

(declare-function archive-zip-extract "arc-mode" (archive name))
(declare-function vowls--parse-archive-uri "vowls-server" (uri &optional server))

(defcustom vowls-xref-wait 1.0
  "Seconds `xref-find-definitions' waits for the servers while no input arrives."
  :type 'number
  :group 'vowls
  :package-version '(vowls . "0.2.0"))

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
  "Return FILE normalized without contacting a remote host."
  (when file
    (if-let* ((remote (file-remote-p file)))
        (concat remote (expand-file-name (file-local-name file) "/"))
      (expand-file-name file))))

(defun vowls--location-target (uri server)
  "Return the normalized target of URI from SERVER, or nil.
Return a file path string for `file://' URIs, or a cons (ARCHIVE . MEMBER)
for `zipfile://' and `jar:file://' URIs."
  (if-let* ((path (vowls-uri-to-path uri server)))
      (vowls--normalize-file path)
    (when-let* ((archive (vowls--parse-archive-uri uri server)))
      (cons (vowls--normalize-file (car archive)) (cdr archive)))))

(defun vowls--target-remote-p (target)
  "Return the remote prefix of TARGET, or nil when TARGET is local."
  (file-remote-p (if (consp target) (car target) target)))

(defvar-local vowls--archive-entry nil
  "Cons (ARCHIVE . MEMBER) when this buffer shows a read-only archive member.")
(put 'vowls--archive-entry 'permanent-local t)

(defun vowls--archive-buffer (archive member)
  "Return the live buffer showing MEMBER of ARCHIVE, or nil."
  (let ((target (cons (vowls--normalize-file archive) member)))
    (cl-find-if (lambda (buf)
                  (equal (buffer-local-value 'vowls--archive-entry buf) target))
                (buffer-list))))

(defun vowls--target-buffer (target)
  "Return the live buffer visiting TARGET, or nil."
  (if (consp target)
      (vowls--archive-buffer (car target) (cdr target))
    (vowls--file-buffer target)))

(defun vowls--archive-escape-unzip-member (member)
  "Escape wildcard characters in MEMBER for `unzip'."
  (replace-regexp-in-string "[[?*]" "[\\&]" member))

(defun vowls--insert-archive-member (archive member)
  "Insert MEMBER from zip ARCHIVE into the current buffer.
Return non-nil on success, nil otherwise."
  (let ((start (point))
        (coding-system-for-read 'utf-8)
        (status nil))
    (condition-case nil
        (if-let* ((remote (file-remote-p archive)))
            (let ((default-directory (or (file-name-directory archive)
                                         (concat remote "/"))))
              (setq status
                    (process-file "unzip" nil '(t nil) nil "-qq" "-c"
                                  (file-local-name archive)
                                  (vowls--archive-escape-unzip-member member))))
          (when (and (file-regular-p archive) (file-readable-p archive))
            (require 'arc-mode)
            (let ((inhibit-message t))
              (setq status (archive-zip-extract archive member)))))
      (error (setq status nil)))
    (if (or (eql status 0) (eq status t))
        t
      (delete-region start (point))
      nil)))

(defun vowls--archive-major-mode (member)
  "Select a major mode for an archive buffer showing MEMBER."
  (let* ((name (file-name-sans-versions member))
         (mode (or (let ((case-fold-search nil))
                     (assoc-default name auto-mode-alist #'string-match))
                   (let ((case-fold-search t))
                     (assoc-default name auto-mode-alist #'string-match)))))
    (if (and (symbolp mode) (fboundp mode))
        (set-auto-mode-0 mode)
      (set-auto-mode))))

(defun vowls--open-archive-member (archive member)
  "Return a read-only buffer showing MEMBER of zip ARCHIVE.
Reuse an existing live buffer when one is already open."
  (let ((archive (vowls--normalize-file archive)))
    (or (vowls--archive-buffer archive member)
        (let ((buffer (generate-new-buffer
                       (format "%s (%s)"
                               (file-name-nondirectory member)
                               (file-name-nondirectory archive))))
              (ok nil))
          (unwind-protect
              (with-current-buffer buffer
                (unless (vowls--insert-archive-member archive member)
                  (user-error "[vowls] Cannot read %s in %s" member archive))
                (setq default-directory
                      (or (file-name-directory archive) default-directory))
                (goto-char (point-min))
                (condition-case err
                    (vowls--archive-major-mode member)
                  (error (message "[vowls] %s" (error-message-string err))))
                (setq vowls--archive-entry (cons archive member)
                      buffer-undo-list nil)
                (set-buffer-modified-p nil)
                (read-only-mode 1)
                (setq ok t)
                buffer)
            (unless ok
              (when (buffer-live-p buffer)
                (kill-buffer buffer))))))))

(cl-defstruct (vowls--archive-location
               (:constructor vowls--make-archive-location (archive member line column)))
  "An xref location inside a zip or jar archive.
LINE is one-based and COLUMN is zero-based."
  archive member line column)

(cl-defmethod xref-location-group ((location vowls--archive-location))
  "Return the display group of archive LOCATION."
  (format "%s::%s"
          (vowls--archive-location-archive location)
          (vowls--archive-location-member location)))

(cl-defmethod xref-location-line ((location vowls--archive-location))
  "Return the one-based line number of archive LOCATION."
  (vowls--archive-location-line location))

(cl-defmethod xref-location-marker ((location vowls--archive-location))
  "Return a marker at archive LOCATION, opening a read-only buffer if needed."
  (pcase-let (((cl-struct vowls--archive-location archive member line column) location))
    (with-current-buffer (vowls--open-archive-member archive member)
      (save-restriction
        (widen)
        (save-excursion
          (goto-char (point-min))
          (ignore-errors
            (beginning-of-line line)
            (goto-char (min (line-end-position) (+ (point) column))))
          (point-marker))))))

(defun vowls--make-xref-location (target line column)
  "Return an xref location for TARGET at one-based LINE and zero-based COLUMN."
  (if (consp target)
      (vowls--make-archive-location (car target) (cdr target) line column)
    (xref-make-file-location target line column)))

(defun vowls--insert-local-target (target &optional cache)
  "Insert the contents of local TARGET into the current buffer.
Use and update CACHE when non-nil.  Return non-nil when text was inserted."
  (let ((cached (and cache (gethash target cache))))
    (cond
     ((stringp cached)
      (insert cached)
      t)
     ((eq cached 'missing)
      nil)
     ((consp target)
      (if (vowls--insert-archive-member (car target) (cdr target))
          (progn
            (when cache (puthash target (buffer-string) cache))
            t)
        (when cache (puthash target 'missing cache))
        nil))
     ((file-readable-p target)
      (insert-file-contents target)
      (when cache (puthash target (buffer-string) cache))
      t)
     (t
      (when cache (puthash target 'missing cache))
      nil))))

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
FILE is a file path string or a cons (ARCHIVE . MEMBER).
LINES is the list of (LINE . TEXT) read from a remote FILE.
FILE-CACHE caches unvisited file or archive contents within one search."
  (let ((buffer (vowls--target-buffer file))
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
                          (xref-make-match summary
                                           (vowls--make-xref-location file (1+ line) column)
                                           len)))))
                  entries))))
      (if buffer
          (with-current-buffer buffer (save-restriction (widen) (make)))
        (with-temp-buffer
          (if (vowls--target-remote-p file)
              (vowls--insert-lines lines)
            (vowls--insert-local-target file cache))
          (make))))))

(defun vowls--group-locations (results &optional file-cache)
  "Return an alist of (TARGET (LOCATION . SERVER) ...) of the RESULTS.
RESULTS is a list of (SERVER . LOCATIONS).  TARGET is a normalized file
path or (ARCHIVE . MEMBER).  Duplicates are removed by normalized target
and character position, caching unvisited local targets in FILE-CACHE
when non-nil."
  (let ((files nil)
        (cache (or file-cache vowls--local-file-cache))
        (seen (make-hash-table :test #'equal))
        (local-bufs (make-hash-table :test #'equal)))
    (unwind-protect
        (dolist (result results)
          (let ((server (car result)) (locations (cdr result)))
            (dolist (location (cond ((null locations) nil)
                                    ((and (listp locations) (keywordp (car locations))) (list locations))
                                    (t (append locations nil))))
              (let* ((parts (vowls--location-parts location))
                     (file (vowls--location-target (car parts) server))
                     (start (or (plist-get (cdr parts) :start) '(:line 0 :character 0)))
                     (key
                      (when file
                        (if-let* ((buf (vowls--target-buffer file)))
                            (with-current-buffer buf
                              (cons file (vowls--lsp-line-column start server)))
                          (let ((tmp (and (not (vowls--target-remote-p file))
                                          (or (gethash file local-bufs)
                                              (let ((b (generate-new-buffer " *vowls-xref-tmp*")))
                                                (if (with-current-buffer b
                                                      (vowls--insert-local-target file cache))
                                                    (puthash file b local-bufs)
                                                  (kill-buffer b)
                                                  (puthash file 'missing local-bufs)))))))
                            (if (bufferp tmp)
                                (with-current-buffer tmp
                                  (cons file (vowls--lsp-line-column start server)))
                              (list file
                                    (and server (vowls-server-position-encoding server))
                                    (or (plist-get start :line) 0)
                                    (or (plist-get start :character) 0))))))))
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
  "Return the GROUPS whose target is remote and not visited."
  (cl-remove-if-not (lambda (group)
                      (and (vowls--target-remote-p (car group))
                           (not (vowls--target-buffer (car group)))))
                    groups))

(defun vowls--read-remote-groups (groups)
  "Return a vow for an alist of (TARGET . LINES) of the remote targets in GROUPS."
  (vow-then
   (vow-all
    (mapcar (lambda (host)
              (vowls--remote-lines
               (mapcar (pcase-lambda (`(,target . ,entries))
                         (cons target
                               (cl-loop for (location . _) in entries
                                        for range = (cdr (vowls--location-parts location))
                                        for start = (or (plist-get range :start)
                                                        '(:line 0 :character 0))
                                        for end = (or (plist-get range :end) start)
                                        collect (or (plist-get start :line) 0)
                                        collect (or (plist-get end :line) 0))))
                       (cdr host))))
            (seq-group-by (lambda (group) (vowls--target-remote-p (car group))) groups)))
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

(vow-defun vowls--request-all (feature method params-function &optional token)
  "Ask every server for FEATURE with METHOD and return a vow for the answers.
PARAMS-FUNCTION is called with each server and returns the params.
The vow is fulfilled with a list of (SERVER . RESULT) of the servers
that answered.  A request the server dropped because the document
changed is sent again.  TOKEN cancels the requests."
  (let ((buffer (current-buffer))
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
                          token on-retry))
                       servers)))
             for server in servers
             when (eq (plist-get result :status) 'fulfilled)
             collect (cons server (plist-get result :value)))
          (vow-buffer-killed nil))
      (set-marker marker nil))))

(defun vowls--request-retrying (buffer server method params-function token &optional on-retry attempt)
  "Send METHOD to SERVER in BUFFER, retrying up to 3 times on ContentModified.
PARAMS-FUNCTION returns the params of each attempt, cancelled by TOKEN.
ON-RETRY, when non-nil, is called with SERVER before retry ATTEMPT."
  (let ((tries (or attempt 0)))
    (if (not (buffer-live-p buffer))
        (vow-rejected (list 'vowls-cancelled method))
      (condition-case err
          (vow-catch
           (with-current-buffer buffer
             (vowls-request server method (funcall params-function) :token token))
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
                                               token on-retry (1+ tries)))))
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

(defun vowls--xref-at (identifier feature method)
  "Return the xrefs of IDENTIFIER for FEATURE with METHOD, waiting a little."
  (let* ((pos (and (> (length identifier) 0)
                   (get-text-property 0 'vowls-point identifier)))
         (buffer (current-buffer))
         (window (selected-window))
         (window-buf (window-buffer window))
         (tick (buffer-chars-modified-tick))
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
         (handed-off nil)
         (xrefs (unwind-protect
                    (let ((res (vowls--wait shown vowls-xref-wait)))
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
                                        token)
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
         (archive (and uri (not path) (vowls--parse-archive-uri uri server)))
         (line (plist-get (plist-get (plist-get location :range) :start) :line))
         (container (plist-get sym :containerName)))
    (string-join
     (delq nil (list (plist-get sym :name)
                     (and (stringp container) (not (string-empty-p container)) container)
                     (and uri
                          (concat (cond
                                   (path (file-relative-name
                                          path (project-root (vowls-server-project server))))
                                   (archive (format "%s::%s"
                                                    (file-name-nondirectory (car archive))
                                                    (cdr archive)))
                                   (t uri))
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
                                               (lambda (_) (list :query input)) new)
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

(defun vowls--xref-setup ()
  "Use the vowls xref backend in the current buffer."
  (add-hook 'xref-backend-functions #'vowls-xref-backend nil t))

(defun vowls--xref-teardown ()
  "Stop using the vowls xref backend in the current buffer."
  (remove-hook 'xref-backend-functions #'vowls-xref-backend t))

(provide 'vowls-xref)

;;; vowls-xref.el ends here
