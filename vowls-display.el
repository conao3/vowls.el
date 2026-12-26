;;; vowls-display.el --- Eldoc, semantic tokens, inlay hints and more  -*- lexical-binding: t; -*-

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

;; Hover and signature help go through the asynchronous callback of
;; eldoc.  Semantic tokens are kept with an index of the first token of
;; each line, so painting a region starts at its first line.  Inlay
;; hints are asked for the visible part of each window.  Document
;; symbols for imenu are fetched in the background, and imenu shows the
;; latest ones.  File watches registered by the servers are added a few
;; directories at a time, up to `vowls-max-file-watches'.

;;; Code:

(require 'cl-lib)
(require 'eldoc)
(require 'imenu)
(require 'filenotify)
(require 'vowls-route)

(defcustom vowls-semantic-tokens t
  "Non-nil means paint the buffers with the semantic tokens of the servers."
  :type 'boolean
  :group 'vowls
  :package-version '(vowls . "0.2.0"))

(defcustom vowls-inlay-hints t
  "Non-nil means show the inlay hints of the servers."
  :type 'boolean
  :group 'vowls
  :package-version '(vowls . "0.2.0"))

(defcustom vowls-display-idle-time 0.3
  "Seconds of idle time after a change before tokens and hints are asked again."
  :type 'number
  :group 'vowls
  :package-version '(vowls . "0.2.0"))

(defcustom vowls-max-file-watches 1000
  "Maximum number of directories watched for the servers."
  :type 'natnum
  :group 'vowls
  :package-version '(vowls . "0.2.0"))

(defface vowls-inlay-hint '((t :inherit shadow :height 0.9))
  "Face of inlay hints."
  :group 'vowls)

(defface vowls-type-hint '((t :inherit vowls-inlay-hint))
  "Face of type inlay hints."
  :group 'vowls)

(defface vowls-parameter-hint '((t :inherit vowls-inlay-hint))
  "Face of parameter inlay hints."
  :group 'vowls)

(eval-and-compile
(defconst vowls--semantic-token-types
  '(("namespace" . font-lock-keyword-face) ("type" . font-lock-type-face)
    ("class" . font-lock-type-face) ("enum" . font-lock-type-face)
    ("interface" . font-lock-type-face) ("struct" . font-lock-type-face)
    ("typeParameter" . font-lock-type-face) ("parameter" . font-lock-variable-name-face)
    ("variable" . font-lock-variable-name-face) ("property" . font-lock-property-use-face)
    ("enumMember" . font-lock-constant-face) ("event" . font-lock-variable-name-face)
    ("function" . font-lock-function-name-face) ("method" . font-lock-function-name-face)
    ("macro" . font-lock-preprocessor-face) ("keyword" . font-lock-keyword-face)
    ("modifier" . font-lock-function-name-face) ("comment" . font-lock-comment-face)
    ("string" . font-lock-string-face) ("number" . font-lock-constant-face)
    ("regexp" . font-lock-string-face) ("operator" . font-lock-function-name-face)
    ("decorator" . font-lock-type-face))
  "Semantic token types and the faces their faces inherit from.")

(defconst vowls--semantic-token-modifiers
  '(("declaration" . font-lock-function-name-face) ("definition" . font-lock-function-name-face)
    ("readonly" . font-lock-constant-face) ("static" . font-lock-keyword-face)
    ("deprecated" . flymake-note) ("abstract" . font-lock-keyword-face)
    ("async" . font-lock-preprocessor-face) ("modification" . font-lock-function-name-face)
    ("documentation" . font-lock-doc-face) ("defaultLibrary" . font-lock-builtin-face))
  "Semantic token modifiers and the faces their faces inherit from."))

(defmacro vowls--define-semantic-faces ()
  "Define a face for each semantic token type and modifier."
  `(progn
     ,@(cl-loop for (name . parent) in (append vowls--semantic-token-types
                                               vowls--semantic-token-modifiers)
                collect `(defface ,(intern (format "vowls-semantic-%s" name))
                           '((t :inherit ,parent))
                           ,(format "Face of the semantic token `%s'." name)
                           :group 'vowls))))

(vowls--define-semantic-faces)

(setq vowls-semantic-token-faces
      (mapcar (lambda (e) (cons (car e) (intern (format "vowls-semantic-%s" (car e)))))
              vowls--semantic-token-types))

(setq vowls-semantic-token-modifier-faces
      (mapcar (lambda (e) (cons (car e) (intern (format "vowls-semantic-%s" (car e)))))
              (cl-remove-if (lambda (e) (member (car e) '("declaration" "definition" "readonly"
                                                          "static" "abstract" "async"
                                                          "modification" "documentation")))
                            vowls--semantic-token-modifiers)))


;;; Eldoc

(defvar-local vowls--eldoc-tokens nil
  "Tokens of the hover and signature requests in flight.")

(defun vowls--markdown-inline (text)
  "Render inline Markdown in TEXT for ElDoc."
  (let ((offset 0) parts
        (regexp (concat "\\(`+\\)\\([^`\n]+\\)\\1"
                        "\\|\\*\\*\\(.+?\\)\\*\\*"
                        "\\|\\[\\([^]\n]+\\)\\](\\([^)\n]+\\))")))
    (while (string-match regexp text offset)
      (let ((beg (match-beginning 0))
            (end (match-end 0))
            (code (match-string 2 text))
            (bold (match-string 3 text))
            (label (match-string 4 text))
            (url (match-string 5 text)))
        (push (substring text offset beg) parts)
        (push (cond (code (propertize code 'face 'fixed-pitch))
                    (bold (let ((rendered (vowls--markdown-inline bold)))
                            (add-face-text-property 0 (length rendered) 'bold t rendered)
                            rendered))
                    (t (propertize label 'face 'link 'help-echo url)))
              parts)
        (setq offset end)))
    (apply #'concat (nreverse (cons (substring text offset) parts)))))

(defun vowls--markdown-string (text)
  "Render Markdown TEXT for ElDoc."
  (let (fence lines)
    (dolist (line (split-string text "\n"))
      (cond
       (fence
        (if (string-match-p (concat "\\`[ \t]*" (regexp-quote fence)
                                    (regexp-quote (substring fence 0 1)) "*[ \t]*\\'")
                            line)
            (setq fence nil)
          (push (propertize line 'face 'fixed-pitch) lines)))
       ((string-match "\\`[ \t]*\\(```+\\|~~~+\\)" line)
        (setq fence (match-string 1 line)))
       ((string-match "\\`[ \t]*#\\{1,6\\}[ \t]+\\(.+?\\)[ \t]*\\'" line)
        (let ((heading (vowls--markdown-inline (match-string 1 line))))
          (add-face-text-property 0 (length heading) 'bold t heading)
          (push heading lines)))
       (t (push (vowls--markdown-inline line) lines))))
    (string-join (nreverse lines) "\n")))

(defun vowls--markup-string (contents)
  "Return the rendered text of the LSP hover CONTENTS."
  (cond ((stringp contents) (vowls--markdown-string contents))
        ((vectorp contents) (mapconcat #'vowls--markup-string contents "\n"))
        ((listp contents)
         (when-let* ((value (plist-get contents :value)))
           (cond ((plist-get contents :language) (propertize value 'face 'fixed-pitch))
                 ((equal (plist-get contents :kind) "markdown") (vowls--markdown-string value))
                 (t value))))))

(vow-defun vowls--eldoc-request (servers method params-function render callback)
  "Ask SERVERS with METHOD and pass the answers to CALLBACK.
PARAMS-FUNCTION takes a server and returns the params.  RENDER takes
an answer and returns a string or nil."
  (let ((point (point))
        (version vowls--version)
        (token (vowls-token-create)))
    (push token vowls--eldoc-tokens)
    (let ((settled
           (condition-case _err
               (unwind-protect
                   (vow-await
                    (vow-all-settled
                     (mapcar (lambda (server)
                               (vowls-request server method (funcall params-function server)
                                              :token token))
                             servers)))
                 (setq vowls--eldoc-tokens (delq token vowls--eldoc-tokens)))
             (vow-buffer-killed nil))))
      (let* ((texts (when (and settled (= (point) point) (= vowls--version version)
                               (not (vowls-token-cancelled token)))
                      (cl-loop for result in settled
                               for answer = (and (eq (plist-get result :status) 'fulfilled)
                                                 (plist-get result :value))
                               for text = (and answer (funcall render answer))
                               for trimmed = (and text (string-trim text))
                               when (and trimmed (not (string-empty-p trimmed)))
                               collect trimmed)))
             (body (and texts (string-join (seq-uniq texts #'equal-including-properties) "\n"))))
        (if (and body (eq method :textDocument/hover))
            (funcall callback body :echo (string-trim (car (split-string body "\n"))))
          (funcall callback body))))))

(defun vowls--eldoc-start (feature method params-function render callback)
  "Start an ElDoc request for FEATURE with METHOD and return non-nil if sent.
PARAMS-FUNCTION and RENDER produce the params and rendered result.
CALLBACK receives the ElDoc text."
  (when-let* ((servers (cl-remove-if-not #'vowls-server-ready-p (vowls-servers-for feature))))
    (vowls-ignore-cancelled
     (vowls--eldoc-request servers method params-function render callback))
    t))

(defun vowls-eldoc-hover (callback &rest _)
  "Show the hover of the symbol at point with ElDoc's CALLBACK."
  (vowls--eldoc-start :hover :textDocument/hover #'vowls-position-params
                      (lambda (hover) (vowls--markup-string (plist-get hover :contents)))
                      callback))

(defun vowls--utf16-to-char (string units)
  "Return the character index in STRING at UTF-16 code unit offset UNITS."
  (let ((len (length string))
        (i 0)
        (u 0))
    (when (integerp units)
      (while (and (< i len) (< u units))
        (setq u (+ u (if (> (aref string i) #xFFFF) 2 1))
              i (1+ i))))
    i))

(defun vowls--render-signature (help)
  "Return the text of the LSP signature HELP."
  (let* ((signatures (plist-get help :signatures))
         (raw-active (plist-get help :activeSignature))
         (active (if (and (integerp raw-active)
                          (<= 0 raw-active)
                          (< raw-active (length signatures)))
                     raw-active
                   0))
         (sig (and (> (length signatures) 0) (aref signatures active))))
    (when (and sig (stringp (plist-get sig :label)))
      (let* ((label (copy-sequence (plist-get sig :label)))
             (params (plist-get sig :parameters))
             (index (if (plist-member sig :activeParameter)
                        (plist-get sig :activeParameter)
                      (plist-get help :activeParameter)))
             (param (and (integerp index) params
                         (<= 0 index) (< index (length params))
                         (aref params index)))
             (plabel (and param (plist-get param :label))))
        (cond ((and (vectorp plabel) (= (length plabel) 2))
               (let ((beg (vowls--utf16-to-char label (aref plabel 0)))
                     (end (vowls--utf16-to-char label (aref plabel 1))))
                 (when (< beg end)
                   (add-face-text-property beg end
                                           'eldoc-highlight-function-argument nil label))))
              ((and (stringp plabel) (not (string-empty-p plabel))
                    (string-match (regexp-quote plabel) label))
               (add-face-text-property (match-beginning 0) (match-end 0)
                                       'eldoc-highlight-function-argument nil label)))
        label))))

(defun vowls-eldoc-signature (callback &rest _)
  "Show the signature of the call at point with eldoc's CALLBACK."
  (vowls--eldoc-start :signature-help :textDocument/signatureHelp #'vowls-position-params
                        #'vowls--render-signature callback))

(defun vowls--eldoc-cancel ()
  "Cancel the eldoc requests when point moves."
  (mapc #'vowls-token-cancel vowls--eldoc-tokens)
  (setq vowls--eldoc-tokens nil))


;;; Document highlights

(defface vowls-document-highlight '((t :inherit highlight))
  "Face for text and read occurrences of the symbol at point."
  :group 'vowls)

(defface vowls-document-highlight-write '((t :inherit vowls-document-highlight :weight bold))
  "Face for write occurrences of the symbol at point."
  :group 'vowls)

(defvar-local vowls--symbol-highlight nil
  "List (SERVER POINT TOKEN) of the active document highlight.")

(defvar-local vowls--symbol-highlight-overlays nil
  "Overlays of the active document highlight.")

(defun vowls--clear-symbol-highlights (&rest _)
  "Cancel the current document highlight and remove its overlays."
  (let ((request vowls--symbol-highlight))
    (setq vowls--symbol-highlight nil)
    (vowls-token-cancel (nth 2 request)))
  (mapc #'delete-overlay vowls--symbol-highlight-overlays)
  (setq vowls--symbol-highlight-overlays nil))

(defun vowls--clear-symbol-highlights-on-move ()
  "Clear document highlights when point moves."
  (when (and vowls--symbol-highlight (/= (point) (cadr vowls--symbol-highlight)))
    (vowls--clear-symbol-highlights)))

(defun vowls-highlight-symbol ()
  "Highlight occurrences of the symbol at point in this document.
Ask the highest-priority server that supports document highlights.
Highlights are removed when point moves or the document changes."
  (interactive)
  (let ((server (or (vowls-server-for :document-highlight)
                    (user-error "[vowls] No server supports document highlights")))
        (buffer (current-buffer))
        (tick (buffer-chars-modified-tick))
        (position (point))
        (token (vowls-token-create)))
    (vowls--clear-symbol-highlights)
    (let ((request (list server position token)))
      (setq vowls--symbol-highlight request)
      (vowls-ignore-cancelled
       (vow-then
        (vowls-request server :textDocument/documentHighlight
                       (vowls-position-params server position) :token token)
        (lambda (highlights)
          (when (buffer-live-p buffer)
            (with-current-buffer buffer
              (when (and (eq request vowls--symbol-highlight)
                         (= tick (buffer-chars-modified-tick)) (= position (point))
                         (memq server vowls--opened) (vowls-server-ready-p server))
                (save-restriction
                  (widen)
                  (seq-doseq (highlight highlights)
                    (let ((region (vowls-lsp-range-to-region (plist-get highlight :range) server)))
                      (when (< (car region) (cdr region))
                        (let ((overlay (make-overlay (car region) (cdr region))))
                          (overlay-put overlay 'face (if (eql (plist-get highlight :kind) 3)
                                                        'vowls-document-highlight-write
                                                      'vowls-document-highlight))
                          (push overlay vowls--symbol-highlight-overlays)))))))))))))))


;;; Semantic tokens

(defvar-local vowls--semantic nil
  "Plist of the semantic tokens of the current buffer.
:server, :version and :data of the latest answer, :lines the index
of the first token of each line, :result-id.")

(defvar-local vowls--semantic-pending nil
  "Cons (SERVER . TOKEN) of the semantic token request in flight.")

(defvar-local vowls--display-timer nil)

(defvar-local vowls--display-retries 0
  "Number of times dropped requests were sent again since the last change.")

(defun vowls--semantic-index (data)
  "Return (LINES . TOKEN-LINES) for the semantic token DATA.
TOKEN-LINES holds the zero-based line of each token, and LINES the
index of the first token on or after each line."
  (let* ((count (/ (length data) 5))
         (token-lines (make-vector count 0))
         (line 0))
    (dotimes (i count)
      (setq line (+ line (aref data (* 5 i))))
      (aset token-lines i line))
    (let ((lines (make-vector (1+ line) -1)) (next count))
      (cl-loop for i from (1- count) downto 0
               do (aset lines (aref token-lines i) i))
      (cl-loop for l from line downto 0
               do (if (< (aref lines l) 0) (aset lines l next) (setq next (aref lines l))))
      (cons lines token-lines))))

(defun vowls--semantic-faces (server type modifiers)
  "Return the faces of the token TYPE with MODIFIERS for SERVER."
  (let* ((legend (vowls-server-capable server :semanticTokensProvider :legend))
         (types (plist-get legend :tokenTypes))
         (mods (plist-get legend :tokenModifiers))
         (faces nil))
    (when (< type (length types))
      (when-let* ((face (cdr (assoc (aref types type) vowls-semantic-token-faces))))
        (push face faces)))
    (dotimes (j (length mods))
      (when (/= 0 (logand modifiers (ash 1 j)))
        (when-let* ((face (cdr (assoc (aref mods j) vowls-semantic-token-modifier-faces))))
          (push face faces))))
    faces))

(defun vowls--semantic-paint (beg end)
  "Paint the semantic tokens from BEG to END.
Painting starts at the first token of the line of BEG."
  (let* ((state vowls--semantic)
         (data (plist-get state :data))
         (server (plist-get state :server))
         (lines (car (plist-get state :index)))
         (token-lines (cdr (plist-get state :index)))
         (cache (plist-get state :faces)))
    (when (and data lines (eql (plist-get state :version) vowls--version))
      (save-excursion
        (save-restriction
          (widen)
          (let* ((count (/ (length data) 5))
                 (first (1- (line-number-at-pos beg t)))
                 (i (if (< first (length lines)) (aref lines first) count))
                 (encoding (vowls-server-position-encoding server))
                 (line 0) (bol (point-min)) (column 0))
            (when (< i count)
              (goto-char (point-min))
              (forward-line (aref token-lines i))
              (setq line (aref token-lines i) bol (point))
              (while (and (< i count) (<= bol end))
                (let* ((j (* 5 i))
                       (tline (aref token-lines i))
                       (dc (aref data (1+ j))))
                  (when (/= tline line)
                    (goto-char bol)
                    (forward-line (- tline line))
                    (setq line tline bol (point)))
                  (setq column (if (or (= i 0) (> (aref data j) 0)) dc (+ column dc)))
                  (when (<= bol end)
                    (goto-char bol)
                    (vowls--move-to-column column encoding)
                    (let ((from (max (point) beg)))
                      (vowls--move-to-column (aref data (+ j 2)) encoding)
                      (let ((to (min (point) end)))
                        (when (< from to)
                          (let* ((key (cons (aref data (+ j 3)) (aref data (+ j 4))))
                                 (faces (or (gethash key cache)
                                            (puthash key (vowls--semantic-faces server (car key) (cdr key))
                                                     cache))))
                            (dolist (f faces)
                              (add-face-text-property from to f)))))))
                  (setq i (1+ i)))))))))))

(defun vowls--semantic-font-lock (limit)
  "Paint the semantic tokens from point to LIMIT, for `font-lock-keywords'."
  (when vowls--semantic
    (vowls--semantic-paint (point) limit))
  nil)

(defun vowls--semantic-apply-delta (data edits)
  "Return DATA with the semantic token EDITS applied."
  (let ((vec (or data []))
        (pos 0)
        (parts nil))
    (dolist (edit (sort (append edits nil)
                        (lambda (a b) (< (plist-get a :start) (plist-get b :start)))))
      (let ((start (plist-get edit :start))
            (delete (or (plist-get edit :deleteCount) 0)))
        (when (or (not (integerp start)) (< start pos)
                  (not (integerp delete)) (< delete 0)
                  (> (+ start delete) (length vec)))
          (error "Invalid semantic token delta edit at %S" start))
        (push (substring vec pos start) parts)
        (push (or (plist-get edit :data) []) parts)
        (setq pos (+ start delete))))
    (push (substring vec pos) parts)
    (apply #'vconcat (nreverse parts))))

(defun vowls--semantic-flush ()
  "Invalidate font-lock for the full document."
  (save-restriction
    (widen)
    (font-lock-flush)))

(defun vowls--semantic-cancel ()
  "Cancel the current semantic token request."
  (let ((pending vowls--semantic-pending))
    (setq vowls--semantic-pending nil)
    (vowls-token-cancel (cdr pending))))

(defun vowls--semantic-request ()
  "Ask for the semantic tokens of the current version and repaint when they arrive."
  (when-let* ((server
               (and vowls-semantic-tokens
                    (cl-find-if (lambda (s)
                                  (and (vowls-server-ready-p s)
                                       (vowls-server-capable-p s :semanticTokensProvider :full)))
                                (vowls-servers-for :semantic-tokens)))))
    (let* ((buffer (current-buffer))
           (version vowls--version)
           (old vowls--semantic)
           (delta (and (eq (plist-get old :server) server)
                       (plist-get old :result-id)
                       (vowls-server-capable-p server :semanticTokensProvider :full :delta)))
           (token (vowls-token-create))
           (pending (cons server token)))
      (vowls--semantic-cancel)
      (setq vowls--semantic-pending pending)
      (vowls-ignore-cancelled
       (vow-finally
        (vow-catch
         (vow-then
          (vowls-request server (if delta :textDocument/semanticTokens/full/delta
                                  :textDocument/semanticTokens/full)
                         (append (list :textDocument (vowls-text-document))
                                 (when delta (list :previousResultId (plist-get old :result-id))))
                         :token token)
          (lambda (answer)
            (when (buffer-live-p buffer)
              (with-current-buffer buffer
                (when (and (= version vowls--version)
                           (vowls-server-ready-p server)
                           (memq server vowls--servers)
                           (eq pending vowls--semantic-pending))
                  (setq vowls--semantic
                        (when answer
                          (let ((data (if (plist-member answer :edits)
                                          (vowls--semantic-apply-delta (plist-get old :data)
                                                                       (plist-get answer :edits))
                                        (plist-get answer :data))))
                            (list :server server :version version :data data
                                  :index (vowls--semantic-index data)
                                  :faces (or (and (eq (plist-get old :server) server)
                                                  (plist-get old :faces))
                                             (make-hash-table :test #'equal))
                                  :result-id (plist-get answer :resultId)))))
                  (vowls--semantic-flush))))))
         (lambda (reason)
           (cond
            ((and (eq (car-safe reason) 'vowls-server-error)
                  (vowls-cancelled-p reason))
             (vowls--display-retry buffer))
            ((and delta
                  (not (vowls-cancelled-p reason))
                  (not (eq (car-safe reason) 'vowls-server-exited)))
             (when (buffer-live-p buffer)
               (with-current-buffer buffer
                 (when (eq (plist-get vowls--semantic :server) server)
                   (setq vowls--semantic
                         (plist-put (copy-sequence vowls--semantic) :result-id nil)))
                 (when (and (bound-and-true-p vowls-mode)
                            (vowls-server-ready-p server)
                            (memq server vowls--servers))
                   (vowls--schedule-display)))))
            (t (vow-rejected reason)))))
        (lambda ()
          (when (buffer-live-p buffer)
            (with-current-buffer buffer
              (when (eq pending vowls--semantic-pending)
                (setq vowls--semantic-pending nil))))))
       #'ignore))))


(defun vowls--display-dropped (buffer)
  "Return a handler of the rejection of a token or hint request in BUFFER.
A request the server dropped, because the document or the index
changed, is sent again after a delay."
  (lambda (reason)
    (if (and (eq (car-safe reason) 'vowls-server-error) (vowls-cancelled-p reason))
        (vowls--display-retry buffer)
      (vow-rejected reason))))

;;; Inlay hints

(defvar-local vowls--inlay-tokens nil
  "Alist of (SERVER . TOKEN) for in-flight inlay hint requests.")

(defun vowls--delete-inlay-hints (beg end &optional server)
  "Delete inlay hints between BEG and END, optionally from SERVER only."
  (dolist (overlay (overlays-in beg (min (point-max) (1+ end))))
    (when (and (overlay-get overlay 'vowls-inlay-hint)
               (or (not server) (eq (overlay-get overlay 'vowls-inlay-server) server))
               (<= beg (overlay-start overlay) end))
      (delete-overlay overlay))))

(defun vowls--inlay-paint (hints server beg end)
  "Replace the inlay hints from BEG to END with HINTS from SERVER."
  (save-excursion
    (save-restriction
      (widen)
      ;; `remove-overlays' misses the empty overlays at END, so delete
      ;; the hints of the region one by one.
      (vowls--delete-inlay-hints beg end server)
      (seq-doseq (hint hints)
        (let ((pos (vowls-lsp-to-pos (plist-get hint :position) server)))
          (when (<= beg pos end)
            (let* ((label (plist-get hint :label))
                   (text (if (stringp label) label
                           (mapconcat (lambda (part) (plist-get part :value)) label "")))
                   (tooltip (plist-get hint :tooltip))
                   (kind (plist-get hint :kind))
                   (after (eql kind 1))
                   (text (concat (if (eq (plist-get hint :paddingLeft) t) " " "")
                                 text
                                 (if (eq (plist-get hint :paddingRight) t) " " "")))
                   (ov (if after (make-overlay pos pos nil t nil) (make-overlay pos pos nil nil t))))
              (when tooltip
                (put-text-property 0 (length text) 'help-echo
                                   (if (stringp tooltip) tooltip (vowls--markup-string tooltip))
                                   text))
              (overlay-put ov 'vowls-inlay-hint t)
              (overlay-put ov 'vowls-inlay-server server)
              (overlay-put ov 'evaporate nil)
              (overlay-put ov (if after 'after-string 'before-string)
                           (propertize text 'face (pcase kind
                                                    (1 'vowls-type-hint)
                                                    (2 'vowls-parameter-hint)
                                                    (_ 'vowls-inlay-hint)))))))))))

(defun vowls--inlay-request-server (server ranges)
  "Ask SERVER for inlay hints in each visible region of RANGES."
  (let ((buffer (current-buffer))
        (version vowls--version)
        (token (vowls-token-create)))
    (vowls-token-cancel (alist-get server vowls--inlay-tokens))
    (setf (alist-get server vowls--inlay-tokens) token)
    (vow-finally
     (vow-all-settled
      (mapcar
       (pcase-lambda (`(,beg . ,end))
         (vow-then (vowls-request server :textDocument/inlayHint
                                  (list :textDocument (vowls-text-document)
                                        :range (vowls-region-to-lsp-range beg end server))
                                  :token token)
                   (lambda (hints)
                     (when (buffer-live-p buffer)
                       (with-current-buffer buffer
                         (when (and (= version vowls--version)
                                    (eq token (alist-get server vowls--inlay-tokens)))
                           (vowls--inlay-paint hints server beg end)))))
                   (vowls--display-dropped buffer)))
       ranges))
     (lambda ()
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (when (eq token (alist-get server vowls--inlay-tokens))
             (setq vowls--inlay-tokens (assq-delete-all server vowls--inlay-tokens)))))))))

(defun vowls--visible-ranges ()
  "Return the merged regions of the current buffer visible in its windows."
  (let (ranges merged)
    (save-excursion
      (dolist (window (get-buffer-window-list (current-buffer) nil 'visible))
        (goto-char (window-start window))
        (let ((beg (line-beginning-position)))
          (goto-char (max beg (or (window-end window t) (point-max))))
          (push (cons beg (line-end-position)) ranges))))
    (dolist (range (sort ranges (lambda (a b) (< (car a) (car b)))))
      (if (and merged (<= (car range) (cdar merged)))
          (setcdr (car merged) (max (cdar merged) (cdr range)))
        (push range merged)))
    (nreverse merged)))

(defun vowls--inlay-request (&optional window)
  "Ask for hints in every window showing the buffer of WINDOW."
  (with-current-buffer (window-buffer (or window (selected-window)))
    (when-let* ((servers (and vowls-inlay-hints
                               (cl-remove-if-not #'vowls-server-ready-p
                                                 (vowls-servers-for :inlay-hints))))
                (ranges (vowls--visible-ranges)))
      (dolist (server servers)
        (vowls--inlay-request-server server ranges)))))

(defun vowls--window-scroll (window &optional _start)
  "Schedule a hint refresh when WINDOW changes."
  (with-current-buffer (window-buffer window)
    (when vowls--servers
      (vowls--schedule-display))))

;;; Scheduling

(defconst vowls--display-max-retries 3
  "Maximum number of times requests the server dropped are sent again.")

(defun vowls--display-request (buffer)
  "Ask for the tokens and hints of BUFFER now."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq vowls--display-timer nil)
      (vowls--semantic-request)
      (when-let* ((window (get-buffer-window buffer 'visible)))
        (vowls--inlay-request window)))))

(defun vowls--schedule-display ()
  "Ask for tokens and hints once Emacs is idle."
  (when vowls--display-timer (cancel-timer vowls--display-timer))
  (setq vowls--display-retries 0
        vowls--display-timer (run-with-idle-timer vowls-display-idle-time nil
                                                  #'vowls--display-request (current-buffer))))

(defun vowls--display-retry (buffer)
  "Ask for the tokens and hints of BUFFER again after a growing delay.
An idle timer would run at once while Emacs is idle.  Give up after
`vowls--display-max-retries' times, until `vowls--schedule-display'
is called again."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and (bound-and-true-p vowls-mode)
                 (not vowls--display-timer)
                 (< vowls--display-retries vowls--display-max-retries))
        (setq vowls--display-timer (run-at-time (* 0.5 (ash 1 vowls--display-retries)) nil
                                                #'vowls--display-request buffer)
              vowls--display-retries (1+ vowls--display-retries))))))

(defun vowls--remove-server-display (server)
  "Remove highlights, hints and tokens from SERVER in the current buffer."
  (when (eq server (car vowls--symbol-highlight))
    (vowls--clear-symbol-highlights))
  (vowls-token-cancel (alist-get server vowls--inlay-tokens))
  (setq vowls--inlay-tokens (assq-delete-all server vowls--inlay-tokens))
  (save-restriction
    (widen)
    (vowls--delete-inlay-hints (point-min) (point-max) server))
  (let ((pending (eq server (car vowls--semantic-pending)))
        (painted (eq server (plist-get vowls--semantic :server))))
    (when pending (vowls--semantic-cancel))
    (when painted
      (setq vowls--semantic nil)
      (vowls--semantic-flush))
    (when (or pending painted) (vowls--schedule-display))))

(defun vowls--display-file-changed ()
  "Discard display state for the old name of the current buffer."
  (dolist (server vowls--servers)
    (vowls--remove-server-display server)))

(defun vowls--refresh-server-display (server)
  "Ask for the tokens and hints of the buffers of SERVER again."
  (dolist (buffer (vowls-server-buffers server))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer (vowls--schedule-display)))))

(defun vowls--display-notification (server method params)
  "Update tokens and hints when METHOD and PARAMS say SERVER is quiescent."
  (when (and (eq method 'experimental/serverStatus) (eq (plist-get params :quiescent) t))
    (vowls--refresh-server-display server)))

(defun vowls--display-event (server event _data)
  "Update or remove tokens and hints of SERVER because of EVENT."
  (pcase event
    ('vowls/exited
     (dolist (buffer (vowls-server-buffers server))
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (vowls--remove-server-display server)))))
    ((or 'workspace/semanticTokens/refresh 'workspace/inlayHint/refresh)
     (vowls--refresh-server-display server))))

(add-hook 'vowls-server-notification-functions #'vowls--display-notification)
(add-hook 'vowls--server-event-functions #'vowls--display-event)


;;; Imenu

(defvar-local vowls--imenu-index nil
  "(VERSION . INDEX) of the latest document symbols.")

(defvar-local vowls--imenu-token nil)

(defun vowls--imenu-from-symbols (symbols server)
  "Return the imenu index of the LSP document SYMBOLS from SERVER."
  (cl-loop for sym across (or symbols [])
           for children = (plist-get sym :children)
           for range = (or (plist-get sym :selectionRange) (plist-get sym :range)
                           (plist-get (plist-get sym :location) :range))
           for pos = (vowls-lsp-to-pos (plist-get range :start) server)
           collect (if (and children (> (length children) 0))
                       (cons (plist-get sym :name)
                             (cons (cons (plist-get sym :name) pos)
                                   (vowls--imenu-from-symbols children server)))
                     (cons (plist-get sym :name) pos))))

(defun vowls--imenu-request ()
  "Fetch the document symbols of the current version in the background."
  (when-let* ((server (vowls-server-for :document-symbol)))
    (let ((buffer (current-buffer)) (version vowls--version) (token (vowls-token-create)))
      (vowls-token-cancel vowls--imenu-token)
      (setq vowls--imenu-token token)
      (vowls-ignore-cancelled
       (vow-then (vowls-request server :textDocument/documentSymbol
                                (list :textDocument (vowls-text-document)) :token token)
                 (lambda (symbols)
                   (when (buffer-live-p buffer)
                     (with-current-buffer buffer
                       (when (eq token vowls--imenu-token)
                         (setq vowls--imenu-token nil
                               vowls--imenu-index
                               (cons version (vowls--imenu-from-symbols symbols server))))))))))))

(defun vowls-imenu-create-index ()
  "Return the latest document symbols, and fetch newer ones in the background.
When none were fetched yet, wait for them while no input arrives."
  (let ((vow (unless (eql (car vowls--imenu-index) vowls--version)
               (vowls--imenu-request))))
    (when (and vow (null vowls--imenu-index))
      (condition-case nil
          (vow-wait-while-no-input vow 1.0)
        ((vow-interrupted vow-timeout) nil)))
    (cdr vowls--imenu-index)))


;;; File watches

(defvar vowls--file-watches (make-hash-table :test #'equal)
  "Map (SERVER . ID) to the file-notify descriptors of a registration.")

(defun vowls--watch-count ()
  "Return the number of directories watched for all servers."
  (let ((n 0))
    (maphash (lambda (_ v) (setq n (+ n (length v)))) vowls--file-watches)
    n))

(defvar vowls--file-watch-tokens (make-hash-table :test #'equal)
  "Map (SERVER . ID) to tokens invalidating asynchronous watch setup.")

(defun vowls--glob-char-class (part)
  "Convert a glob character class PART (`[abc]' or `[!a-z]') to a regexp."
  (let ((cls
         (if (string-prefix-p "[!" part)
             (let* ((inner (substring part 2 -1))
                    (lead-rb (if (string-prefix-p "]" inner) "]" ""))
                    (rest (if (string-prefix-p "]" inner) (substring inner 1) inner)))
               (when (string-prefix-p "-" rest)
                 (setq rest (concat (substring rest 1) "-")))
               (concat "[^" lead-rb "/" rest "]"))
           (let ((inner (substring part 1 -1)))
             (if (string-prefix-p "^" inner)
                 (if (= (length inner) 1)
                     "\\^"
                   (concat "\\(?:\\^\\|[" (substring inner 1) "]\\)"))
               part)))))
    (condition-case nil
        (progn
          (string-match-p cls "")
          cls)
      (invalid-regexp (regexp-quote part)))))

(defun vowls--glob-pattern (glob)
  "Convert the LSP GLOB to an unanchored regexp."
  (let ((offset 0) parts)
    (while (string-match "\\*\\*/?\\|[?*]\\|{[^{}]*}\\|\\[!?\\(?:\\][^]/]*\\|[^]/]+\\)\\]"
                         glob offset)
      (let ((beg (match-beginning 0))
            (end (match-end 0))
            (part (match-string 0 glob)))
        (push (regexp-quote (substring glob offset beg)) parts)
        (push (pcase part
                ("**/" "\\(?:.*/\\)?")
                ("**" ".*")
                ("*" "[^/]*")
                ("?" "[^/]")
                ((pred (lambda (s) (string-prefix-p "[" s)))
                 (vowls--glob-char-class part))
                (_ (concat "\\(?:"
                           (mapconcat #'vowls--glob-pattern
                                      (split-string (substring part 1 -1) ",") "\\|")
                           "\\)")))
              parts)
        (setq offset end)))
    (apply #'concat (nreverse (cons (regexp-quote (substring glob offset)) parts)))))

(defun vowls--glob-regexp (glob)
  "Return a regexp matching file names against the LSP GLOB pattern."
  (concat "\\`" (vowls--glob-pattern glob) "\\'"))

(defun vowls--watch-rule (server root watcher)
  "Return the base, regexp and mask of WATCHER for SERVER in ROOT."
  (let* ((glob (plist-get watcher :globPattern))
         (base (and (listp glob) (plist-get glob :baseUri)))
         (base-path (if base
                        (vowls-uri-to-path (if (stringp base) base (plist-get base :uri)) server)
                      root))
         (pattern (if (stringp glob) glob (plist-get glob :pattern))))
    (when (and base-path (not (vowls--uri-p base-path)) (stringp pattern))
      (list (file-name-as-directory base-path)
            (vowls--glob-regexp (if (and (not base) (string-prefix-p "/" pattern))
                                    (string-remove-prefix (file-local-name root) pattern)
                                  pattern))
            (or (plist-get watcher :kind) 7)))))

(defun vowls--watch-git-directories (server directory)
  "Return a vow for directories under DIRECTORY on SERVER known to Git."
  ;; Without -z, Git quotes names with special or non-ASCII characters.
  (let ((args '("ls-files" "-z" "--cached" "--others" "--exclude-standard")))
    (vow-then
     (if (vowls-server-remote server)
         ;; The remote shell may print messages before the first NUL.
         (vow-then
          (vowls--remote-run directory
                             (format "printf '\\000'; git %s 2>/dev/null" (string-join args " "))
                             "" t)
          (lambda (output) (substring output (1+ (or (string-search "\0" output) -1)))))
       (vow-process-run (append (list "git" "-C" directory) args)
                        :coding 'no-conversion
                        :decode (or file-name-coding-system default-file-name-coding-system
                                    'utf-8-unix)))
     (lambda (output)
       (cons directory
             (mapcar (lambda (file) (file-name-directory (expand-file-name file directory)))
                     (split-string output "\0" t))))
     (lambda (_) (list directory)))))

(defun vowls--register-watches (server id watchers)
  "Watch the directories of SERVER for the file WATCHERS of ID.
Directories are added a few at a time from timers."
  (let* ((root (file-name-as-directory (vowls--project-root (vowls-server-project server))))
         (rules (delq nil (seq-map (lambda (w) (vowls--watch-rule server root w)) watchers)))
         (key (cons server id))
         (token (vow-token-create)))
    (vowls--unregister-watches key)
    (puthash key nil vowls--file-watches)
    (puthash key token vowls--file-watch-tokens)
    (vowls-ignore-cancelled
     (vow-then
      (vow-all (mapcar (lambda (dir) (vowls--watch-git-directories server dir))
                       (delete-dups (mapcar #'car rules))))
      (lambda (groups)
        (vowls--watch-directories server key (delete-dups (apply #'append groups))
                                  rules token))))))

(defun vowls--stop-watch-process (process)
  "Stop watch PROCESS cleanly via EOF and SIGTERM, force-deleting if stuck."
  (when (process-live-p process)
    (let ((timer (run-at-time 1.0 nil
                              (lambda ()
                                (when (process-live-p process)
                                  (ignore-errors (delete-process process)))))))
      (set-process-sentinel
       process
       (lambda (proc _event)
         (unless (process-live-p proc)
           (cancel-timer timer))))
      (when (process-get process 'vowls-tty-pending)
        (vowls--await-tty process)))
    (ignore-errors (process-send-eof process))
    (ignore-errors (signal-process process 'TERM))))

(defun vowls--watch-directories (server key dirs rules token)
  "Watch DIRS for SERVER under KEY for changes matching RULES until TOKEN cancels."
  (when (and dirs (vowls-server-live-p server) (not (vow-token-cancelled token)))
    (if (vowls-server-remote server)
        (when-let* ((limited (seq-take dirs vowls-max-file-watches))
                    (process (vowls--remote-watch
                              limited
                              (lambda (action file)
                                (unless (vow-token-cancelled token)
                                  (vowls--file-changed server (list nil action file) rules))))))
          (if (vow-token-cancelled token)
              (vowls--stop-watch-process process)
            (push process (gethash key vowls--file-watches))))
      (vowls--add-watches server key dirs rules token))))

(defun vowls--add-watches (server key dirs rules token)
  "Add local watches for DIRS under KEY in chunks for SERVER, RULES and TOKEN."
  (let ((chunk (seq-take dirs 50)) (rest (seq-drop dirs 50)))
    (when (and (vowls-server-live-p server) (not (vow-token-cancelled token)))
      (dolist (dir chunk)
        (if (>= (vowls--watch-count) vowls-max-file-watches)
            (progn (setq rest nil)
                   (message "[vowls] Watching only %d directories for %s"
                            vowls-max-file-watches (vowls-server-name server)))
          (when (file-directory-p dir)
            (condition-case nil
                (push (file-notify-add-watch
                       dir '(change)
                       (lambda (event)
                         (unless (vow-token-cancelled token)
                           (vowls--file-changed server event rules))))
                      (gethash key vowls--file-watches))
              (error nil)))))
      (when rest
        (run-at-time 0.05 nil #'vowls--add-watches server key rest rules token)))))

(defun vowls--file-changed (server event rules)
  "Tell SERVER about the file EVENT when its path and kind match RULES."
  (pcase-let ((`(,_ ,action ,file . ,rest) event)
              (case-fold-search nil))
    (if (eq action 'renamed)
        (progn
          (vowls--file-changed server (list nil 'deleted file) rules)
          (vowls--file-changed server (list nil 'created (car rest)) rules))
      (let ((type (pcase action ('created 1) ('changed 2) ('deleted 3))))
        (when (and type (vowls-server-live-p server)
                   (cl-some (pcase-lambda (`(,base ,regexp ,kind))
                              (and (not (zerop (logand kind (ash 1 (1- type)))))
                                   (string-prefix-p base file)
                                   (string-match-p regexp (substring file (length base)))))
                            rules))
          (vowls-notify server :workspace/didChangeWatchedFiles
                        (list :changes (vector (list :uri (vowls-path-to-uri file) :type type)))))))))

(defun vowls--unregister-watches (key)
  "Remove the watches of KEY."
  (vow-token-cancel (gethash key vowls--file-watch-tokens))
  (remhash key vowls--file-watch-tokens)
  (dolist (d (gethash key vowls--file-watches))
    (ignore-errors
      (if (processp d)
          (vowls--stop-watch-process d)
        (file-notify-rm-watch d))))
  (remhash key vowls--file-watches))

(defun vowls--watch-event (server event params)
  "Handle registrations and the exit of SERVER for EVENT with PARAMS."
  (pcase event
    ('vowls/register
     (when (equal (plist-get params :method) "workspace/didChangeWatchedFiles")
       (vowls--register-watches server (plist-get params :id)
                                (plist-get (plist-get params :registerOptions) :watchers))))
    ('vowls/unregister
     (vowls--unregister-watches (cons server (plist-get params :id))))
    ('vowls/exited
     (maphash (lambda (key _) (when (eq (car key) server) (vowls--unregister-watches key)))
              vowls--file-watches))))

(add-hook 'vowls--server-event-functions #'vowls--watch-event)

(defun vowls-display-unload-function ()
  "Undo the global changes of vowls-display for `unload-feature'."
  (remove-hook 'vowls-server-notification-functions #'vowls--display-notification)
  (remove-hook 'vowls--server-event-functions #'vowls--display-event)
  (remove-hook 'vowls--server-event-functions #'vowls--watch-event)
  nil)


;;; Setup

(defvar-local vowls--eldoc-changes nil
  "ElDoc settings that `vowls--display-setup' changed.
`strategy' and `local-strategy' mean it set the strategy over the
global or a local default, and `mode' that it enabled `eldoc-mode'.")

(defun vowls--display-setup ()
  "Set up eldoc, semantic tokens, inlay hints and imenu in the current buffer."
  (when (eq eldoc-documentation-strategy #'eldoc-documentation-default)
    (cl-pushnew (if (local-variable-p 'eldoc-documentation-strategy) 'local-strategy 'strategy)
                vowls--eldoc-changes)
    (setq-local eldoc-documentation-strategy #'eldoc-documentation-compose-eagerly))
  (unless eldoc-mode (cl-pushnew 'mode vowls--eldoc-changes))
  (add-hook 'eldoc-documentation-functions #'vowls-eldoc-hover nil t)
  (add-hook 'eldoc-documentation-functions #'vowls-eldoc-signature nil t)
  (add-hook 'pre-command-hook #'vowls--eldoc-cancel nil t)
  (add-hook 'post-command-hook #'vowls--clear-symbol-highlights-on-move nil t)
  (add-hook 'vowls-document-change-functions #'vowls--clear-symbol-highlights nil t)
  (add-hook 'after-set-visited-file-name-hook #'vowls--display-file-changed nil t)
  (eldoc-mode 1)
  (font-lock-add-keywords nil '((vowls--semantic-font-lock)) 'append)
  (add-hook 'vowls-document-send-functions #'vowls--schedule-display nil t)
  (add-hook 'window-scroll-functions #'vowls--window-scroll nil t)
  (add-hook 'window-size-change-functions #'vowls--window-scroll nil t)
  (add-hook 'window-buffer-change-functions #'vowls--window-scroll nil t)
  (setq-local imenu-create-index-function #'vowls-imenu-create-index)
  (vowls--schedule-display))

(defun vowls--display-teardown ()
  "Remove the eldoc, token, hint and imenu settings of the current buffer."
  (remove-hook 'eldoc-documentation-functions #'vowls-eldoc-signature t)
  (remove-hook 'eldoc-documentation-functions #'vowls-eldoc-hover t)
  (remove-hook 'pre-command-hook #'vowls--eldoc-cancel t)
  (remove-hook 'post-command-hook #'vowls--clear-symbol-highlights-on-move t)
  (remove-hook 'vowls-document-change-functions #'vowls--clear-symbol-highlights t)
  (remove-hook 'after-set-visited-file-name-hook #'vowls--display-file-changed t)
  (font-lock-remove-keywords nil '((vowls--semantic-font-lock)))
  (remove-hook 'vowls-document-send-functions #'vowls--schedule-display t)
  (remove-hook 'window-scroll-functions #'vowls--window-scroll t)
  (remove-hook 'window-size-change-functions #'vowls--window-scroll t)
  (remove-hook 'window-buffer-change-functions #'vowls--window-scroll t)
  (kill-local-variable 'imenu-create-index-function)
  (when (eq eldoc-documentation-strategy #'eldoc-documentation-compose-eagerly)
    (cond ((memq 'strategy vowls--eldoc-changes)
           (kill-local-variable 'eldoc-documentation-strategy))
          ((memq 'local-strategy vowls--eldoc-changes)
           (setq-local eldoc-documentation-strategy #'eldoc-documentation-default))))
  (when (memq 'mode vowls--eldoc-changes) (eldoc-mode -1))
  (setq vowls--eldoc-changes nil)
  (vowls--eldoc-cancel)
  (vowls--clear-symbol-highlights)
  (vowls--semantic-cancel)
  (when vowls--display-timer (cancel-timer vowls--display-timer))
  (vowls-token-cancel vowls--imenu-token)
  (dolist (entry vowls--inlay-tokens) (vowls-token-cancel (cdr entry)))
  (save-restriction
    (widen)
    (vowls--delete-inlay-hints (point-min) (point-max)))
  (setq vowls--semantic nil vowls--display-timer nil
        vowls--imenu-token nil vowls--inlay-tokens nil
        vowls--imenu-index nil)
  (vowls--semantic-flush))

(provide 'vowls-display)

;;; vowls-display.el ends here
