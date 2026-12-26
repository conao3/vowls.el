;;; vowls-server.el --- Server connections and requests for vowls  -*- lexical-binding: t; -*-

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

;; A `vowls-server' is a JSON-RPC connection to one language server.
;; Servers are started and initialized asynchronously, and requests
;; made before the server is ready wait in a queue.  `vowls-request'
;; sends a request and returns a vow, so the caller never waits on the
;; main thread.  A `vow-token' cancels the requests it was given:
;; cancelling sends `$/cancelRequest' and rejects their vows with
;; `vowls-cancelled'.

;;; Code:

(require 'cl-lib)
(require 'eieio)
(require 'jsonrpc)
(require 'project)
(require 'url-util)
(require 'vow)
(require 'vowls-remote)

(defgroup vowls nil
  "Non-blocking LSP client for many servers per buffer."
  :group 'tools
  :link '(url-link :tag "Github" "https://github.com/conao3/vowls.el"))

(defvar vowls-feature-capabilities)

(defcustom vowls-events-buffer-size 0
  "Number of characters kept in the events buffer of each server.
0 keeps no events, and nil keeps all of them.  Logging every message
slows Emacs down with large responses; prefer `vowls-inspector' and
`vowls-inspector-record-mode' to inspect LSP traffic."
  :type '(choice (const :tag "Unlimited" nil) natnum)
  :group 'vowls
  :package-version '(vowls . "0.2.0"))

(defcustom vowls-workspace-configuration nil
  "Settings sent to the servers, in the format of `eglot-workspace-configuration'.
A plist whose keys are the sections the servers ask for, such as
\(:rust-analyzer (:check (:command \"clippy\"))), or a function that
takes the server and returns one.  When nil, the value of
`eglot-workspace-configuration' is used."
  :type '(choice plist function)
  :safe (lambda (v) (and (listp v) (not (functionp v))))
  :group 'vowls
  :package-version '(vowls . "0.2.0"))

(defcustom vowls-initialize-timeout 30
  "Seconds a server has to answer the initialize request.
A server that takes longer is stopped.  Nil waits without a limit."
  :type '(choice (const :tag "No limit" nil) number)
  :group 'vowls
  :package-version '(vowls . "0.3.0"))

(defcustom vowls-connect-hook nil
  "Hook run in no buffer with the server once it has been initialized."
  :type 'hook
  :group 'vowls
  :package-version '(vowls . "0.2.0"))

(define-error 'vowls-error "Vowls error")
(define-error 'vowls-cancelled "Request was cancelled" 'vowls-error)
(define-error 'vowls-timeout "Request timed out" 'vowls-error)
(define-error 'vowls-server-error "Server returned an error" 'vowls-error)
(define-error 'vowls-server-exited "Server exited" 'vowls-error)

(defconst vowls--content-modified -32801 "LSP error code of ContentModified.")
(defconst vowls--request-cancelled -32800 "LSP error code of RequestCancelled.")
(defconst vowls--server-cancelled -32802 "LSP error code of ServerCancelled.")


;;; Tokens

(defalias 'vowls-token-create #'vow-token-create)
(defalias 'vowls-token-cancel #'vow-token-cancel)
(defalias 'vowls-token-cancelled #'vow-token-cancelled)
(defalias 'vowls-token--add #'vow-token-add)
(defalias 'vowls-token--remove #'vow-token-remove)

(defun vowls-cancelled-p (reason)
  "Return non-nil if REASON, a rejection reason, means a cancelled request.
A request is cancelled by its token, or by the server with
RequestCancelled, ServerCancelled or ContentModified."
  (or (eq (car-safe reason) 'vowls-cancelled)
      (eq (car-safe reason) 'vow-cancelled)
      (and (eq (car-safe reason) 'vowls-server-error)
           (memq (nth 1 reason) (list vowls--content-modified vowls--request-cancelled
                                  vowls--server-cancelled)))))


;;; Servers

(defclass vowls-server (jsonrpc-process-connection)
  ((contact :initarg :contact :accessor vowls-server-contact
            :documentation "The contact the server was started with.")
   (project :initarg :project :accessor vowls-server-project
            :documentation "The project the server works on.")
   (language-id :initarg :language-id :initform nil :accessor vowls-server-language-id
                :documentation "LSP language identifier of the documents.")
   (features :initarg :features :initform nil :accessor vowls-server-features
             :documentation "Features to ask the server for, or nil for all it supports.")
   (priority :initarg :priority :initform 0 :accessor vowls-server-priority
             :documentation "Order of the servers for features one server answers.")
   (initialization-options :initarg :initialization-options :initform nil
                           :accessor vowls-server-initialization-options)
   (client-capabilities :initarg :client-capabilities :initform nil
                        :accessor vowls-server-client-capabilities
                        :documentation "Client capability overrides from the contact.")
   (capabilities :initform nil :accessor vowls-server-capabilities
                 :documentation "Server capabilities from the initialize response.")
   (server-info :initform nil :accessor vowls-server-info)
   (status :initform 'starting :accessor vowls-server-status
           :documentation "One of `starting', `ready', `shutdown' and `exited'.")
   (shutdown-timer :initform nil :accessor vowls-server--shutdown-timer)
   (queue :initform nil :accessor vowls-server--queue
          :documentation "Callbacks waiting for startup to finish, newest first.")
   (buffers :initform nil :accessor vowls-server-buffers
            :documentation "Buffers whose documents are open in the server.")
   (position-encoding :initform 'utf-16 :accessor vowls-server-position-encoding
                      :documentation "One of `utf-8', `utf-16' and `utf-32'.")
   (progress :initform nil :accessor vowls-server-progress
             :documentation "Alist of (TOKEN . TEXT) of work done progress.")
   (busy :initform nil :accessor vowls-server-busy
         :documentation "Non-nil while the server reports it is not quiescent.")
   (registrations :initform nil :accessor vowls-server-registrations
                  :documentation "Alist of (ID . STATE) of dynamic registrations.")
   (configuration-cache :initform nil :accessor vowls-server--configuration-cache
                        :documentation "Alist of ((DIRECTORY . MODE) . ENTRY) of dir-locals."))
  :documentation "A connection to one language server.")

(defvar vowls--server-counter 0
  "Sequence number used to give JSON-RPC connections separate buffers.")

(defvar vowls--server-table (make-hash-table :test #'equal)
  "Map (PROJECT-ROOT . CONTACT) to the `vowls-server' started for them.")

(defvar vowls--exited-buffers (make-hash-table :test #'equal)
  "Map (PROJECT-ROOT . CONTACT) to the log buffers of its last failed server.")

(defvar vowls-server-notification-functions nil
  "Abnormal hook called with (SERVER METHOD PARAMS) for every notification.
METHOD is the symbol of an LSP notification SERVER sent, such as
`textDocument/publishDiagnostics'.")

(defvar vowls--server-event-functions nil
  "Abnormal hook called with (SERVER EVENT DATA) for the events of vowls itself.
EVENT is one of:
- `vowls/exited': SERVER exited, and DATA is its status before that;
- `vowls/register' and `vowls/unregister': DATA is a dynamic registration;
- the method of a refresh request from SERVER, like
  `workspace/inlayHint/refresh', with its params as DATA.")

(defvar vowls-server-request-handlers nil
  "Alist of (METHOD . FUNCTION) handling requests from servers.
FUNCTION is called with the server and the params and returns the
result.")

(defun vowls--server-process (server)
  "Return the underlying Emacs process of SERVER, or nil."
  (cond ((fboundp 'jsonrpc--process) (jsonrpc--process server))
        ((slot-exists-p server '-process) (slot-value server '-process))))

(defun vowls--cancel-continuation (server id)
  "Remove continuation ID from SERVER in `jsonrpc'."
  (when (fboundp 'jsonrpc--remove)
    (jsonrpc--remove server id)))

(defun vowls--run-server-hook (hook server name data)
  "Call the functions of HOOK with SERVER, NAME and DATA.
An error in one of them does not keep the others from running."
  (run-hook-wrapped
   hook
   (lambda (fn)
     (condition-case err
         (funcall fn server name data)
       (error
        (message "[vowls] Error in %s from %S: %s" hook fn (error-message-string err))))
     nil)))

(defun vowls--run-event-hook (server event data)
  "Run `vowls--server-event-functions' for SERVER, EVENT and DATA."
  (vowls--run-server-hook 'vowls--server-event-functions server event data))

(cl-defmethod initialize-instance :after ((server vowls-server) _slots)
  "Let SERVER wait for its tty again, because `jsonrpc' replaced the filter."
  (let ((process (vowls--server-process server)))
    (when (process-get process 'vowls-tty-pending)
      (vowls--await-tty process))))

(cl-defmethod jsonrpc-connection-send :around ((server vowls-server) &rest args)
  "Send the message ARGS once the process of SERVER can take input."
  (vowls--when-process-ready
   (vowls--server-process server)
   (lambda () (apply #'cl-call-next-method server args))))

(defun vowls-server-name (server)
  "Return a short name for SERVER."
  (jsonrpc-name server))

(defun vowls-server-live-p (server)
  "Return non-nil if SERVER has not exited."
  (and server (memq (vowls-server-status server) '(starting ready))
       (jsonrpc-running-p server)))

(defun vowls-server-ready-p (server)
  "Return non-nil if SERVER is initialized and running."
  (and (eq (vowls-server-status server) 'ready) (jsonrpc-running-p server)))

(defun vowls-server-capable (server &rest path)
  "Return the capability of SERVER at PATH of keywords, or nil.
A capability of `:json-false' is nil."
  (let ((value (vowls-server-capabilities server)))
    (while (and path value)
      (setq value (and (listp value) (plist-get value (pop path)))))
    (unless (eq value :json-false) value)))

(defun vowls-server-capable-p (server &rest path)
  "Return non-nil if SERVER announces the capability at PATH.
An empty options object counts as present."
  (let* ((key (car (last path)))
         (parent (if (cdr path)
                     (apply #'vowls-server-capable server (butlast path))
                   (vowls-server-capabilities server)))
         (entry (and (listp parent) (plist-member parent key))))
    (and entry (not (eq (cadr entry) :json-false)))))

(defun vowls-server-when-ready (server function)
  "Call FUNCTION once SERVER leaves the starting state."
  (if (eq (vowls-server-status server) 'starting)
      (push function (vowls-server--queue server))
    (funcall function)))

(defun vowls--drain-server-queue (server)
  "Run the queued callbacks of SERVER in the order they were added."
  (let ((queue (nreverse (vowls-server--queue server))))
    (setf (vowls-server--queue server) nil)
    (dolist (function queue)
      (condition-case err
          (funcall function)
        (error (message "[%s] %s" (jsonrpc-name server) (error-message-string err)))))))

(defun vowls--project-root (project)
  "Return the root directory of PROJECT."
  (expand-file-name (project-root project)))

(defun vowls-path-to-uri (path)
  "Return the file URI of PATH, as the host PATH is on names it.
Return PATH untouched when it is a URI, which came from a server.
Drive letters of Windows are not supported."
  (if (vowls--uri-p path)
      path
    (concat "file://"
            (url-hexify-string (file-local-name (expand-file-name path)) url-path-allowed-chars))))

(defun vowls-server-remote (server)
  "Return the remote prefix of the files of SERVER, or nil when they are local."
  (file-remote-p (project-root (vowls-server-project server))))

(defun vowls-uri-to-path (uri &optional server)
  "Return the file name of URI sent by SERVER.
Return a URI of another scheme untouched, because the handlers in
`file-name-handler-alist' may open it, and nil when URI names no file.
Windows URIs like \"file:///c:/\" are not supported."
  (cond
   ((not (vowls--uri-p uri)) nil)
   ((string-prefix-p "file://" uri t)
    (let ((rest (substring uri 7)))
      (when (string-prefix-p "localhost/" rest t)
        (setq rest (substring rest 9)))
      (when (string-prefix-p "/" rest)
        (let ((path (url-unhex-string rest)))
          (concat (and server (vowls-server-remote server))
                  (decode-coding-string path 'utf-8))))))
   (t uri)))

(defvar vowls--uri-projects (make-hash-table :test #'equal)
  "Map non-file URIs in locations to the project of the server that sent them.")

(defun vowls--command (contact)
  "Return the command list of CONTACT, a list of strings and a plist."
  (cl-loop for x in contact while (stringp x) collect x))

(defun vowls--contact-plist (contact)
  "Return the plist after the command of CONTACT."
  (if (integerp (cadr contact)) (cddr contact)
    (cl-loop for tail on contact unless (stringp (car tail)) return tail)))

(defvar vowls-semantic-token-faces nil
  "Alist of (TYPE . FACE) of the semantic token types vowls asks for.")
(defvar vowls-semantic-token-modifier-faces nil
  "Alist of (MODIFIER . FACE) of the semantic token modifiers vowls asks for.")

(defun vowls--client-capabilities ()
  "Return the capabilities of vowls."
  (list
   :workspace (list
               :applyEdit t
               :workspaceEdit '(:documentChanges t)
               :didChangeWatchedFiles '(:dynamicRegistration t :relativePatternSupport t)
               :symbol '(:dynamicRegistration :json-false)
               :executeCommand '(:dynamicRegistration :json-false)
               :semanticTokens '(:refreshSupport t)
               :inlayHint '(:refreshSupport t)
               :diagnostics '(:refreshSupport t)
               :configuration t
               :workspaceFolders t)
   :textDocument
   (list
    :synchronization '(:dynamicRegistration :json-false :willSave :json-false
                       :willSaveWaitUntil :json-false :didSave t)
    :completion (list :dynamicRegistration :json-false
                      :completionItem
                      (list :snippetSupport (if (fboundp 'yas-expand-snippet) t :json-false)
                            :deprecatedSupport t
                            :documentationFormat ["markdown" "plaintext"]
                            :resolveSupport '(:properties ["documentation" "detail"
                                                           "additionalTextEdits"])
                            :tagSupport '(:valueSet [1])
                            :insertReplaceSupport :json-false)
                      :contextSupport t)
    :hover '(:dynamicRegistration :json-false :contentFormat ["markdown" "plaintext"])
    :signatureHelp '(:dynamicRegistration :json-false
                     :signatureInformation (:parameterInformation (:labelOffsetSupport t)
                                            :documentationFormat ["markdown" "plaintext"]
                                            :activeParameterSupport t))
    :references '(:dynamicRegistration :json-false)
    :definition '(:dynamicRegistration :json-false :linkSupport t)
    :declaration '(:dynamicRegistration :json-false :linkSupport t)
    :implementation '(:dynamicRegistration :json-false :linkSupport t)
    :typeDefinition '(:dynamicRegistration :json-false :linkSupport t)
    :documentSymbol '(:dynamicRegistration :json-false :hierarchicalDocumentSymbolSupport t)
    :documentHighlight '(:dynamicRegistration :json-false)
    :codeAction '(:dynamicRegistration :json-false
                  :resolveSupport (:properties ["edit" "command"])
                  :dataSupport t
                  :codeActionLiteralSupport
                  (:codeActionKind (:valueSet ["quickfix" "refactor" "refactor.extract"
                                               "refactor.inline" "refactor.rewrite"
                                               "source" "source.organizeImports"]))
                  :isPreferredSupport t)
    :formatting '(:dynamicRegistration :json-false)
    :rangeFormatting '(:dynamicRegistration :json-false)
    :onTypeFormatting '(:dynamicRegistration :json-false)
    :rename '(:dynamicRegistration :json-false :prepareSupport t)
    :semanticTokens (list :dynamicRegistration :json-false
                          :requests '(:full (:delta t))
                          :overlappingTokenSupport t
                          :multilineTokenSupport :json-false
                          :tokenTypes (vconcat (mapcar #'car vowls-semantic-token-faces))
                          :tokenModifiers (vconcat (mapcar #'car vowls-semantic-token-modifier-faces))
                          :formats ["relative"])
    :callHierarchy '(:dynamicRegistration :json-false)
    :typeHierarchy '(:dynamicRegistration :json-false)
    :codeLens '(:dynamicRegistration :json-false)
    :documentLink '(:dynamicRegistration :json-false :tooltipSupport t)
    :inlayHint '(:dynamicRegistration :json-false)
    :diagnostic '(:dynamicRegistration :json-false)
    :publishDiagnostics '(:relatedInformation :json-false :versionSupport t
                          :tagSupport (:valueSet [1 2])))
   :window '(:workDoneProgress t :showDocument (:support :json-false))
   :general '(:positionEncodings ["utf-32" "utf-8" "utf-16"])
   :experimental '(:serverStatusNotification t)))

(defun vowls--merge-capabilities (defaults overrides)
  "Merge capability plists DEFAULTS and OVERRIDES without changing either.
Merge nested plists recursively and replace other values, including arrays."
  (let ((result (copy-sequence defaults)))
    (while overrides
      (let* ((key (pop overrides))
             (value (pop overrides))
             (old (plist-get result key)))
        (setf (plist-get result key)
              (if (and (keywordp (car-safe old)) (keywordp (car-safe value)))
                  (vowls--merge-capabilities old value)
                value))))
    result))

(defun vowls--server-primary-buffer (server)
  "Return a live buffer attached to SERVER, or nil.
Prefer files of the project to URIs, which are outside of it."
  (or (cl-find-if (lambda (b)
                    (and (buffer-live-p b)
                         (not (vowls--uri-p (buffer-local-value 'buffer-file-name b)))))
                  (vowls-server-buffers server))
      (cl-find-if #'buffer-live-p (vowls-server-buffers server))
      (cl-find-if (lambda (b)
                    (and (buffer-live-p b)
                         (memq server (buffer-local-value 'vowls--servers b))))
                  (buffer-list))))

(defun vowls--dir-local-configuration (server directory mode)
  "Return cached dir-local settings entry for SERVER, DIRECTORY and MODE."
  (if (and (vowls-server-remote server) (not enable-remote-dir-locals))
      'none
    (let* ((dir (file-name-as-directory directory))
           (key (cons dir mode))
           (cached (cdr (assoc key (vowls-server--configuration-cache server)))))
      (or cached
          (let ((entry
                 (with-temp-buffer
                   (setq default-directory dir
                         major-mode (or mode 'fundamental-mode))
                   (condition-case nil
                       (hack-dir-local-variables-non-file-buffer)
                     (error nil))
                   (cond
                    ((local-variable-p 'vowls-workspace-configuration)
                     (cons 'vowls vowls-workspace-configuration))
                    ((local-variable-p 'eglot-workspace-configuration)
                     (cons 'eglot (bound-and-true-p eglot-workspace-configuration)))
                    (t 'none)))))
            (push (cons key entry) (vowls-server--configuration-cache server))
            entry)))))

(defun vowls--workspace-configuration (server &optional scope-uri)
  "Return the workspace configuration plist for SERVER and optional SCOPE-URI."
  (let* ((root (file-name-as-directory
                (vowls--project-root (vowls-server-project server))))
         (scope-path (let ((path (vowls-uri-to-path scope-uri server)))
                       (and (not (vowls--uri-p path)) path)))
         (primary (vowls--server-primary-buffer server))
         (target-buf (if scope-uri
                         (and scope-path (vowls--file-buffer scope-path))
                       primary))
         (mode (cond (target-buf (buffer-local-value 'major-mode target-buf))
                     (primary (buffer-local-value 'major-mode primary))
                     (t 'fundamental-mode)))
         (dir (cond
               ((and target-buf
                     (not (vowls--uri-p (buffer-local-value 'buffer-file-name target-buf))))
                (buffer-local-value 'default-directory target-buf))
               (scope-path
                (if (or (directory-name-p scope-path)
                        (equal (directory-file-name scope-path)
                               (directory-file-name root))
                        (and (not (file-remote-p scope-path))
                             (file-directory-p scope-path)))
                    (file-name-as-directory scope-path)
                  (or (file-name-directory scope-path) root)))
               (t root)))
         (dir-entry nil)
         (dir-lookup (lambda ()
                       (or dir-entry
                           (setq dir-entry
                                 (vowls--dir-local-configuration server dir mode)))))
         (config
          (cond
           ((and target-buf
                 (local-variable-p 'vowls-workspace-configuration target-buf))
            (buffer-local-value 'vowls-workspace-configuration target-buf))
           ((eq (car-safe (funcall dir-lookup)) 'vowls)
            (cdr dir-entry))
           ((default-value 'vowls-workspace-configuration))
           ((and target-buf
                 (local-variable-p 'eglot-workspace-configuration target-buf))
            (buffer-local-value 'eglot-workspace-configuration target-buf))
           ((eq (car-safe (funcall dir-lookup)) 'eglot)
            (cdr dir-entry))
           ((and (default-boundp 'eglot-workspace-configuration)
                 (default-value 'eglot-workspace-configuration))))))
    (if (functionp config)
        (if (and target-buf (buffer-live-p target-buf))
            (with-current-buffer target-buf (funcall config server))
          (with-temp-buffer
            (setq default-directory dir
                  major-mode mode)
            (funcall config server)))
      config)))

(defun vowls--configuration-section (config section)
  "Return the value of SECTION, a dotted string, in CONFIG."
  (if (null section)
      config
    (let ((value config))
      (dolist (key (split-string section "\\." t))
        (setq value (and (listp value) (plist-get value (intern (concat ":" key))))))
      value)))

(defun vowls--handle-request (server method params)
  "Answer the request METHOD with PARAMS from SERVER."
  (pcase method
    ('workspace/configuration
     (vconcat (mapcar (lambda (item)
                        (vowls--configuration-section
                         (vowls--workspace-configuration server (plist-get item :scopeUri))
                         (plist-get item :section)))
                      (plist-get params :items))))
    ('window/workDoneProgress/create nil)
    ('client/unregisterCapability
     (seq-doseq (reg (or (plist-get params :unregisterations)
                         (plist-get params :unregistrations)))
       (vowls--run-event-hook server 'vowls/unregister reg))
     nil)
    ('client/registerCapability
     (dolist (reg (append (plist-get params :registrations) nil))
       (vowls--run-event-hook server 'vowls/register reg))
     nil)
    ('workspace/workspaceFolders
     (vector (list :uri (vowls-path-to-uri (vowls--project-root (vowls-server-project server)))
                   :name (file-local-name (vowls--project-root (vowls-server-project server))))))
    ('window/showMessageRequest
     (message "[%s] %s" (vowls-server-name server) (plist-get params :message))
     nil)
    ((or 'workspace/semanticTokens/refresh 'workspace/inlayHint/refresh
         'workspace/diagnostic/refresh 'workspace/codeLens/refresh)
     (vowls--run-event-hook server method params)
     nil)
    (_
     (if-let* ((handler (alist-get method vowls-server-request-handlers)))
         (funcall handler server params)
       (signal 'jsonrpc-error `((jsonrpc-error-code . -32601)
                                (jsonrpc-error-message . "Unhandled method")))))))

(defvar vowls--partial-result-handlers (make-hash-table :test #'equal)
  "Map partial result tokens to the functions receiving their values.")

(defvar vowls--partial-result-counter 0)

(defun vowls-partial-result-token (function)
  "Return a new partial result token whose values are passed to FUNCTION.
Call `vowls-forget-partial-result-token' when the request is done."
  (let ((token (format "vowls-partial-%d" (cl-incf vowls--partial-result-counter))))
    (puthash token function vowls--partial-result-handlers)
    token))

(defun vowls-forget-partial-result-token (token)
  "Stop passing the values of the partial result TOKEN."
  (remhash token vowls--partial-result-handlers))

(defun vowls--log-message (server text)
  "Add TEXT to the standard error buffer of SERVER."
  (when-let* ((buffer (jsonrpc-stderr-buffer server))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (let* ((inhibit-read-only t)
             (process (get-buffer-process buffer))
             ;; Standard error goes on at the mark of its process.
             (mark (and process (process-mark process))))
        (save-excursion
          (goto-char (or (and mark (marker-position mark)) (point-max)))
          (unless (bolp) (insert "\n"))
          (insert text "\n")
          (when mark (set-marker mark (point) buffer)))))))

(defun vowls--handle-notification (server method params)
  "Handle the notification METHOD with PARAMS from SERVER."
  (pcase method
    ('window/showMessage
     (let ((text (plist-get params :message)))
       ;; Log (4) and Debug (5) messages are not for the echo area.
       (if (memql (plist-get params :type) '(4 5))
           (vowls--log-message server text)
         (message "[%s] %s" (vowls-server-name server) text))))
    ((and '$/progress
          (let (and handler (pred identity))
            (gethash (plist-get params :token) vowls--partial-result-handlers)))
     (funcall handler server (plist-get params :value)))
    ('$/progress
     (let* ((token (plist-get params :token))
            (value (plist-get params :value))
            (text (pcase (plist-get value :kind)
                    ("end" nil)
                    (_ (string-join (delq nil (list (plist-get value :title)
                                                    (plist-get value :message)
                                                    (when-let* ((p (plist-get value :percentage)))
                                                      (format "%d%%" p))))
                                    " ")))))
       (setf (vowls-server-progress server)
             (if text
                 (cons (cons token text) (assoc-delete-all token (vowls-server-progress server)))
               (assoc-delete-all token (vowls-server-progress server))))
       (force-mode-line-update t)))
    ('experimental/serverStatus
     (setf (vowls-server-busy server) (not (eq (plist-get params :quiescent) t)))
     (force-mode-line-update t)))
  (vowls--run-server-hook 'vowls-server-notification-functions server method params))

(defun vowls--start-process (name command)
  "Start the server process NAME running COMMAND."
  (vowls--make-process
   :name name
   :command command
   :connection-type 'pipe
   :coding 'utf-8-emacs-unix
   :noquery t
   :stderr (get-buffer-create (format "*%s stderr*" name))))

(defun vowls--initialize-failed (server reason)
  "Stop SERVER, which did not initialize because of REASON."
  (when (eq (vowls-server-status server) 'starting)
    (message "[%s] initialize failed: %s (See buffer *%s stderr*)"
             (jsonrpc-name server) reason (jsonrpc-name server))
    (when (jsonrpc-running-p server)
      (delete-process (vowls--server-process server)))
    (vowls--on-shutdown server)))

(defun vowls--initialize (server)
  "Send initialize to SERVER and make it ready when it answers.
Stop SERVER when it takes longer than `vowls-initialize-timeout'."
  (let ((root (vowls--project-root (vowls-server-project server))))
    (jsonrpc-async-request
     server :initialize
     (list :processId (unless (vowls-server-remote server) (emacs-pid))
           :clientInfo '(:name "vowls")
           :rootPath (file-local-name root)
           :rootUri (vowls-path-to-uri root)
           :initializationOptions (or (vowls-server-initialization-options server)
                                      (make-hash-table))
           :capabilities (vowls--merge-capabilities
                          (vowls--client-capabilities)
                          (vowls-server-client-capabilities server))
           :workspaceFolders (vector (list :uri (vowls-path-to-uri root)
                                           :name (file-local-name root))))
     :success-fn
     (lambda (result)
       (when (eq (vowls-server-status server) 'starting)
         (setf (vowls-server-capabilities server) (plist-get result :capabilities)
               (vowls-server-info server) (plist-get result :serverInfo)
               (vowls-server-position-encoding server)
               (pcase (plist-get (plist-get result :capabilities) :positionEncoding)
                 ("utf-8" 'utf-8) ("utf-32" 'utf-32) (_ 'utf-16))
               (vowls-server-status server) 'ready)
         (jsonrpc-notify server :initialized (make-hash-table))
         (when-let* ((config (vowls--workspace-configuration server)))
           (jsonrpc-notify server :workspace/didChangeConfiguration (list :settings config)))
         (vowls--drain-server-queue server)
         (run-hook-with-args 'vowls-connect-hook server)
         (force-mode-line-update t)))
     :error-fn
     (lambda (err) (vowls--initialize-failed server (plist-get err :message)))
     :timeout-fn
     (lambda ()
       (vowls--initialize-failed
        server (format "no answer in %s seconds" vowls-initialize-timeout)))
     :timeout vowls-initialize-timeout)))

(defun vowls--server-log-buffers (server)
  "Return the live standard error and events buffers of SERVER."
  (seq-filter #'buffer-live-p
              (list (jsonrpc-stderr-buffer server)
                    ;; `jsonrpc-events-buffer' would create a missing one.
                    (get-buffer (format "*%s events*" (jsonrpc-name server))))))

(defun vowls--dispose-log-buffers (server key failed)
  "Kill the log buffers of SERVER, started for KEY.
When FAILED is non-nil, keep them in place of those of the server for
KEY that failed before."
  (let* ((buffers (vowls--server-log-buffers server))
         (stderr (jsonrpc-stderr-buffer server))
         (process (and (buffer-live-p stderr) (get-buffer-process stderr))))
    (when process
      (set-process-sentinel process #'ignore)
      (if failed
          ;; Let the last words of the server arrive.  A child it left
          ;; behind may keep the pipe open, so do not wait for its end.
          (run-at-time 1 nil #'delete-process process)
        (delete-process process)))
    (when failed
      (mapc (lambda (buffer) (when (buffer-live-p buffer) (kill-buffer buffer)))
            (gethash key vowls--exited-buffers))
      (puthash key buffers vowls--exited-buffers)
      ;; `jsonrpc' hides the buffer; show it to those who look for the cause.
      (when (buffer-live-p stderr)
        (with-current-buffer stderr
          (rename-buffer (string-remove-prefix " " (buffer-name)) t))))
    (unless failed (mapc #'kill-buffer buffers))))

(defun vowls--on-shutdown (server)
  "Forget SERVER, whose process has exited.
Its log buffers stay only when it was not asked to exit."
  (let ((status (vowls-server-status server))
        (key (vowls--server-key (vowls-server-project server)
                                (vowls-server-contact server))))
    (unless (eq status 'exited)
      (when-let* ((timer (vowls-server--shutdown-timer server)))
        (cancel-timer timer))
      (setf (vowls-server-status server) 'exited
            (vowls-server--shutdown-timer server) nil)
      (when (eq (gethash key vowls--server-table) server)
        (remhash key vowls--server-table))
      (vowls--drain-server-queue server)
      (vowls--run-event-hook server 'vowls/exited status)
      (setf (vowls-server-buffers server) nil)
      (vowls--dispose-log-buffers server key (memq status '(starting ready)))
      (when-let* ((proc (vowls--server-process server))
                  (out-buf (process-buffer proc)))
        (when (buffer-live-p out-buf)
          (kill-buffer out-buf)))
      (when-let* ((remote (vowls-server-remote server)))
        (unless (cl-some (lambda (s) (equal (vowls-server-remote s) remote))
                         (vowls-servers))
          (vowls--stop-remote-reader remote)))
      (force-mode-line-update t))))

(defun vowls--server-key (project contact)
  "Return the key for servers started with PROJECT and CONTACT."
  (cons (vowls--project-root project) contact))

(defconst vowls--valid-contact-keys
  '(:initializationOptions :clientCapabilities :vowls-features :vowls-priority)
  "Allowed keyword keys in a server contact plist.")

(defun vowls--validate-contact-plist (contact plist)
  "Warn when PLIST in CONTACT contains unknown keys or `:vowls-features'."
  (let ((tail plist))
    (while (consp tail)
      (let ((key (car tail)))
        (unless (memq key vowls--valid-contact-keys)
          (display-warning
           'vowls
           (format "Unknown contact option %S in %S" key contact)
           :warning)))
      (setq tail (cddr tail))))
  (when (plist-member plist :vowls-features)
    (let ((features (plist-get plist :vowls-features)))
      (if (not (listp features))
          (display-warning
           'vowls
           (format "Invalid :vowls-features %S in %S (expected a list)"
                   features contact)
           :warning)
        (when (boundp 'vowls-feature-capabilities)
          (dolist (feat features)
            (unless (assq feat vowls-feature-capabilities)
              (display-warning
               'vowls
               (format "Unknown feature %S in :vowls-features of %S"
                       feat contact)
               :warning))))))))

(defun vowls--initialize-tcp (server)
  "Initialize SERVER when its socket opens, preserving JSON-RPC cleanup."
  (let* ((process (vowls--server-process server))
         (sentinel (process-sentinel process))
         (timer (when vowls-initialize-timeout
                  (run-at-time vowls-initialize-timeout nil
                               #'vowls--initialize-failed server "connection timeout"))))
    (cl-labels ((connected (proc event)
                  (unless (eq (process-status proc) 'connect)
                    (when timer (cancel-timer timer))
                    (set-process-sentinel proc sentinel)
                    (if (eq (process-status proc) 'open)
                        (when (eq (vowls-server-status server) 'starting)
                          (vowls--initialize server))
                      (funcall sentinel proc event)))))
      (set-process-sentinel process #'connected)
      ;; A local connection can already be open.
      (connected process "connection failed"))))

(defun vowls-server-start (project contact &optional language-id)
  "Return the server for PROJECT and CONTACT, starting it if needed.
CONTACT lists a program and arguments or a TCP host and port, then an
optional plist as in `vowls-server-programs'.  Its `:clientCapabilities'
plist overrides individual fields of the default client capabilities.
LANGUAGE-ID is the LSP language of the documents."
  (let* ((key (vowls--server-key project contact))
         (server (gethash key vowls--server-table)))
    (when (memq :autoport contact)
      (user-error "[vowls] Unsupported :autoport contact: %S" contact))
    (if (vowls-server-live-p server)
        server
      (let* ((port (and (integerp (cadr contact)) (cadr contact)))
             (command (vowls--command contact))
             (plist (vowls--contact-plist contact))
             (name (format "vowls: %s %s #%d" (file-name-nondirectory (car command))
                           (file-name-nondirectory
                            (directory-file-name (vowls--project-root project)))
                           (cl-incf vowls--server-counter)))
             (default-directory (vowls--project-root project)))
        (when (and port (not (and (<= 1 port 65535) (stringp (car contact))
                                  (not (string-empty-p (car contact))))))
          (user-error "[vowls] Invalid TCP contact: %S" contact))
        (unless (or port (executable-find (car command) t))
          (user-error "[vowls] Program not found: %s" (car command)))
        (vowls--validate-contact-plist contact plist)
        (setq server
              (vowls-server
               :name name
               :process (lambda ()
                          (if port
                              (make-network-process
                               :name name :host (car contact) :service port
                               :nowait t :noquery t :coding 'binary)
                            (vowls--start-process name command)))
               :events-buffer-config (list :size vowls-events-buffer-size :format 'full)
               :request-dispatcher #'vowls--handle-request
               :notification-dispatcher #'vowls--handle-notification
               :on-shutdown #'vowls--on-shutdown
               :contact contact
               :project project
               :language-id language-id
               :features (plist-get plist :vowls-features)
               :priority (or (plist-get plist :vowls-priority) 0)
               :client-capabilities (plist-get plist :clientCapabilities)
               :initialization-options (plist-get plist :initializationOptions)))
        (puthash key server vowls--server-table)
        (when-let* ((remote (vowls-server-remote server)))
          (vowls--ensure-remote-reader remote))
        (if port (vowls--initialize-tcp server) (vowls--initialize server))
        server))))

(defun vowls-server-shutdown (server)
  "Ask SERVER to shut down and exit, without waiting."
  (when (vowls-server-live-p server)
    (setf (vowls-server-status server) 'shutdown
          (vowls-server--shutdown-timer server)
          (run-at-time 3 nil #'delete-process (vowls--server-process server)))
    (vowls--drain-server-queue server)
    (let* ((process (vowls--server-process server))
           (exit (lambda (_)
                   (ignore-errors (jsonrpc-notify server :exit :jsonrpc-omit))
                   (when (eq (process-type process) 'network)
                     (delete-process process)))))
      (if (eq (process-status process) 'connect)
          (delete-process process)
        (jsonrpc-async-request server :shutdown :jsonrpc-omit
                               :success-fn exit :error-fn exit :timeout nil)))))

(defun vowls-servers ()
  "Return the list of running servers."
  (let (servers)
    (maphash (lambda (_ s) (when (vowls-server-live-p s) (push s servers))) vowls--server-table)
    servers))


;;; Requests

(defvar vowls-before-request-functions nil
  "Abnormal hook called with the server before a request is sent.
The documents of the current buffer use it to send pending changes.")

(cl-defun vowls-request (server method params &key token timeout)
  "Send METHOD with PARAMS to SERVER and return a vow for the result.
The vow is fulfilled with the result.  It is rejected with
\(vowls-server-error CODE MESSAGE) when the server answers with an
error, with (vowls-server-exited NAME) when SERVER is not ready or
exits before answering, with (vowls-cancelled METHOD) when TOKEN is
cancelled, and with (vowls-timeout METHOD) after TIMEOUT seconds.
The request waits until SERVER is ready.  Nothing waits on the main
thread."
  (pcase-let ((`(,vow ,resolve ,reject) (vow-with-resolvers))
              (buffer (current-buffer)))
    (if (and token (vowls-token-cancelled token))
        (funcall reject (list 'vowls-cancelled method))
      (let ((deadline (and timeout (+ (float-time) timeout)))
            done id cancel send timer)
        (cl-labels
            ((finish ()
               (setq done t)
               (when timer
                 (cancel-timer timer)
                 (setq timer nil))
               (setf (vowls-server--queue server) (delq send (vowls-server--queue server)))
               (vowls-token--remove token cancel))
             (fail (reason)
               (unless done
                 (finish)
                 (funcall reject reason)))
             (cancel-remote ()
               (when id
                 (vowls--cancel-continuation server id)
                 (when (jsonrpc-running-p server)
                   (ignore-errors (jsonrpc-notify server :$/cancelRequest (list :id id))))))
             (expire ()
               (unless done
                 (cancel-remote)
                 (fail (list 'vowls-timeout method)))))
          (setq send
                (lambda ()
                  (unless done
                    (condition-case err
                        (if (not (vowls-server-ready-p server))
                            (fail (list 'vowls-server-exited (vowls-server-name server)))
                          (when (buffer-live-p buffer)
                            (with-current-buffer buffer
                              (run-hook-with-args 'vowls-before-request-functions server)))
                          (cond
                           (done nil)
                           ((not (vowls-server-ready-p server))
                            (fail (list 'vowls-server-exited (vowls-server-name server))))
                           ((and deadline (<= (- deadline (float-time)) 0))
                            (expire))
                           (t
                            (setq id
                                  (car (jsonrpc-async-request
                                        server method params
                                        :success-fn (lambda (result)
                                                      (unless done
                                                        (finish)
                                                        (funcall resolve result)))
                                        :error-fn (lambda (err)
                                                    (fail (if (vowls-server-ready-p server)
                                                              (list 'vowls-server-error
                                                                    (plist-get err :code)
                                                                    (plist-get err :message))
                                                            (list 'vowls-server-exited
                                                                  (vowls-server-name server)))))
                                        :timeout nil))))))
                      (error (fail err))))))
          (setq cancel (lambda ()
                         (unless done
                           (cancel-remote)
                           (fail (list 'vowls-cancelled method)))))
          (when timeout (setq timer (run-at-time timeout nil #'expire)))
          (vowls-token--add token cancel)
          (vowls-server-when-ready server send))))
    vow))

(defun vowls--execute-command (server command arguments)
  "Run COMMAND on SERVER with ARGUMENTS, an array or nil if omitted."
  (vowls-request server :workspace/executeCommand
                 (append (list :command command)
                         (when arguments (list :arguments arguments)))))

(defun vowls-notify (server method params)
  "Send the notification METHOD with PARAMS to SERVER once it is ready."
  (vowls-server-when-ready
   server (lambda ()
            (when (vowls-server-ready-p server)
              (jsonrpc-notify server method params)))))

(defun vowls-ignore-cancelled (vow &optional function)
  "Return VOW with cancellations ignored.
Other rejections are passed to FUNCTION, or shown with `message'."
  (vow-catch vow (lambda (reason)
                   (cond ((vowls-cancelled-p reason) nil)
                         (function (funcall function reason))
                         (t (message "[vowls] %s" (vowls-error-message reason)) nil)))))

(defun vowls-error-message (reason)
  "Return a message describing the rejection REASON."
  (pcase reason
    (`(vowls-server-error ,_code ,message) (or message "server error"))
    (`(vowls-timeout ,method) (format "%s timed out" method))
    (`(vowls-server-exited ,name) (format "%s exited" name))
    ((pred (lambda (r) (and (consp r) (symbolp (car r)) (get (car r) 'error-conditions))))
     (error-message-string reason))
    (_ (format "%S" reason))))

(provide 'vowls-server)

;;; vowls-server.el ends here
