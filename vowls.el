;;; vowls.el --- Non-blocking LSP client for many servers per buffer  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Version: 0.2.1
;; Keywords: tools languages
;; Package-Requires: ((emacs "31.1") (vow "0.2.0"))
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

;; vowls is a Language Server Protocol client that attaches several
;; servers to one buffer.  Every request returns a vow (see the vow
;; package), so Emacs stays responsive while the servers answer.
;; Commands that need an immediate answer can wait briefly and stop
;; waiting when input arrives.
;;
;; Start it with `vowls-ensure' in the hooks of the major modes:
;;
;;   (add-hook 'rust-mode-hook #'vowls-ensure)
;;
;; The servers come from `vowls-server-programs', which has the format
;; of `eglot-server-programs' and lists several servers for one mode:
;;
;;   (setq vowls-server-programs
;;         '((python-ts-mode . (("ruff" "server") ("ty" "server")))))
;;
;; Modes missing from it use `eglot-server-programs'.

;;; Code:

(require 'cl-lib)
(require 'vowls-server)
(require 'vowls-document)
(require 'vowls-route)
(require 'vowls-diagnostics)
(require 'vowls-completion)
(require 'vowls-xref)
(require 'vowls-edit)
(require 'vowls-display)
(require 'vowls-inspector)

(defvar eglot-server-programs)

(defcustom vowls-server-programs nil
  "Servers for each major mode, in the format of `eglot-server-programs'.
Each element is (MODES . CONTACTS).  MODES is a major mode, a list of
them, or (MODE :language-id ID).  CONTACTS is one contact, a list of
contacts, or a function returning either.  A contact is a list of the
program and its arguments, optionally followed by a plist with
`:initializationOptions', `:clientCapabilities' (a plist merged
recursively into the default client capabilities, with contact values
taking precedence), `:vowls-features' (the features to ask the
server for) and `:vowls-priority' (larger is asked first for features
one server answers).  Major modes missing here use
`eglot-server-programs'.  Contacts that ask for a TCP connection,
like (\"localhost\" 8080) or one with `:autoport', are skipped."
  :type '(alist :key-type sexp :value-type sexp)
  :group 'vowls
  :package-version '(vowls . "0.2.0"))

(defcustom vowls-autoshutdown t
  "Non-nil means shut a server down when its last buffer is killed."
  :type 'boolean
  :group 'vowls
  :package-version '(vowls . "0.2.0"))

(defcustom vowls-autoreconnect 3
  "Maximum automatic reconnect attempts per server in 60 seconds.
Nil disables automatic reconnection after an unexpected exit."
  :type '(choice (const :tag "Disabled" nil) natnum)
  :group 'vowls
  :package-version '(vowls . "0.2.0"))

(defvar vowls--reconnect-attempts (make-hash-table :test #'equal)
  "Map (PROJECT-ROOT . CONTACT) to recent automatic reconnect times.")

(defvar-keymap vowls-mode-map
  :doc "Keymap of `vowls-mode'."
  "<remap> <xref-find-references>" #'vowls-find-references
  "C-c C-l r" #'vowls-rename
  "C-c C-l a" #'vowls-code-actions
  "C-c C-l ." #'vowls-code-action-quickfix
  "C-c C-l f" #'vowls-format
  "C-c C-l s" #'vowls-workspace-symbol
  "C-c C-l h" #'vowls-highlight-symbol
  "C-c C-l q" #'vowls-shutdown)


;;; Finding servers

(defun vowls--mode-matches (key mode)
  "Return the language id when KEY of a server program entry matches MODE.
Return t when KEY matches without giving a language id, nil otherwise."
  (cl-flet ((one (k)
              (cond ((symbolp k) (and (provided-mode-derived-p mode k) t))
                    ((and (consp k) (symbolp (car k)) (keywordp (cadr k)))
                     (and (provided-mode-derived-p mode (car k))
                          (or (plist-get (cdr k) :language-id) t))))))
    (if (and (consp key) (not (keywordp (cadr key))))
        (cl-some #'one key)
      (one key))))

(defun vowls--contacts (value project)
  "Return the list of contacts of the server program VALUE for PROJECT."
  (let ((value (if (functionp value)
                   (condition-case err
                       (pcase (cdr (func-arity value))
                         (0 (funcall value))
                         (1 (funcall value nil))
                         (_ (funcall value nil project)))
                     (error
                      (message "[vowls] Contact function failed: %s"
                               (error-message-string err))
                      nil))
                 value)))
    (cond ((null value) nil)
          ((stringp (car-safe value)) (list value))
          ((and (consp value) (consp (car value)) (stringp (caar value))) value)
          ((and (consp value) (symbolp (car value)) (stringp (cadr value))) (list (cdr value)))
          (t (user-error "[vowls] Unsupported server program: %S" value)))))

(defconst vowls--language-ids
  '(("c++" . "cpp")
    ("c#" . "csharp")
    ("js" . "javascript")
    ("js2" . "javascript")
    ("jsx" . "javascriptreact")
    ("js-jsx" . "javascriptreact")
    ("ts" . "typescript")
    ("tsx" . "typescriptreact")
    ("typescript-tsx" . "typescriptreact")
    ("sh" . "shellscript")
    ("bash" . "shellscript")
    ("objc" . "objective-c")
    ("py" . "python")
    ("elisp" . "emacs-lisp")
    ("lisp-interaction" . "emacs-lisp")
    ("makefile-gmake" . "makefile")
    ("makefile-bsdmake" . "makefile")
    ("plain-tex" . "tex")
    ("mhtml" . "html")
    ("nxml" . "xml")
    ("conf-toml" . "toml"))
  "Alist mapping major-mode stems to standard LSP language identifiers.")

(defun vowls--language-id (mode)
  "Return the LSP language identifier for major MODE."
  (or (get mode 'eglot-language-id)
      (let ((stem (string-remove-suffix
                   "-mode" (string-remove-suffix "-ts-mode" (symbol-name mode)))))
        (or (cdr (assoc stem vowls--language-ids))
            stem))))

(defun vowls--lookup (mode project)
  "Return (LANGUAGE-ID . CONTACTS) of the servers for MODE in PROJECT."
  (cl-flet ((lookup (programs)
              (cl-loop for (key . value) in programs
                       for id = (vowls--mode-matches key mode)
                       when id
                       return (cons (if (stringp id) id (vowls--language-id mode))
                                    (vowls--contacts value project)))))
    (or (lookup vowls-server-programs)
        (progn (require 'eglot) (lookup eglot-server-programs)))))


;;; The minor mode

(defun vowls-buffer-servers ()
  "Return a fresh list of servers attached to the current buffer.
Servers are in priority order and may still be starting."
  (copy-sequence vowls--servers))

(defun vowls--mode-line ()
  "Return the mode line text of the servers of the current buffer."
  (concat
   " vowls["
   (mapconcat (lambda (server)
                (let ((name (file-name-nondirectory (car (vowls--command (vowls-server-contact server))))))
                  (concat name
                          (pcase (vowls-server-status server)
                            ('starting ":starting")
                            ('exited ":exited")
                            (_ (cond ((vowls-server-progress server)
                                      (format ":%s" (cdar (vowls-server-progress server))))
                                     ((vowls-server-busy server) ":busy")
                                     (t "")))))))
              vowls--servers ",")
   "]"))

(defvar-local vowls--flymake-enabled nil
  "Non-nil if `vowls-mode' enabled `flymake-mode' in the current buffer.")

(define-minor-mode vowls-mode
  "Minor mode for buffers whose documents vowls keeps in its servers.
Use `vowls-ensure' to start it: that command finds and attaches the
servers, and this mode alone attaches none.
\\{vowls-mode-map}"
  :lighter (:eval (vowls--mode-line))
  :keymap vowls-mode-map
  (if vowls-mode
      (progn
        (add-hook 'before-change-functions #'vowls--before-change nil t)
        (add-hook 'after-change-functions #'vowls--after-change nil t)
        (add-hook 'after-save-hook #'vowls--did-save nil t)
        (add-hook 'kill-buffer-hook #'vowls--buffer-killed nil t)
        (add-hook 'change-major-mode-hook #'vowls--buffer-killed nil t)
        (add-hook 'after-set-visited-file-name-hook #'vowls--visited-file-changed nil t)
        (vowls--diagnostics-setup)
        (vowls--completion-setup)
        (vowls--xref-setup)
        (vowls--edit-setup)
        (vowls--display-setup)
        (dolist (server vowls--servers) (vowls--did-open server))
        (unless (bound-and-true-p flymake-mode)
          (setq vowls--flymake-enabled t))
        (flymake-mode 1)
        ;; Flymake may ask before a server is ready to answer a pull.
        (dolist (server vowls--servers)
          (when (eq (vowls-server-status server) 'starting)
            (vowls--diagnostics-start server t))))
    (remove-hook 'before-change-functions #'vowls--before-change t)
    (remove-hook 'after-change-functions #'vowls--after-change t)
    (remove-hook 'after-save-hook #'vowls--did-save t)
    (remove-hook 'kill-buffer-hook #'vowls--buffer-killed t)
    (remove-hook 'change-major-mode-hook #'vowls--buffer-killed t)
    (remove-hook 'after-set-visited-file-name-hook #'vowls--visited-file-changed t)
    (vowls--diagnostics-teardown)
    (vowls--completion-teardown)
    (vowls--xref-teardown)
    (vowls--edit-teardown)
    (vowls--display-teardown)
    (vowls--did-close)
    (vowls--document-teardown)
    (when vowls--flymake-enabled
      (flymake-mode -1))
    (setq vowls--servers nil
          vowls--flymake-enabled nil)))

(defun vowls--buffer-killed ()
  "Close the document of the current buffer and shut idle servers down."
  (let ((servers vowls--servers))
    (when vowls-mode (vowls-mode -1))
    (when vowls-autoshutdown
      (dolist (server servers)
        (run-at-time
         0 nil
         (lambda ()
           (unless (vowls--server-buffers server)
             (vowls-server-shutdown server))))))))

(defun vowls--detach-server (server &optional keep-server)
  "Remove document and feature state of SERVER from the current buffer.
Keep SERVER in `vowls--servers' when KEEP-SERVER is non-nil."
  (unless keep-server
    (setq vowls--servers (delq server vowls--servers)))
  (vowls--close-document server)
  (when-let* ((backend (alist-get server vowls--flymake-backends)))
    (vowls--remove-flymake-backend server backend))
  (vowls--remove-server-display server)
  (vowls--eldoc-cancel)
  (vowls--cancel-code-action)
  (when (eq (car vowls--on-type-triggers) server)
    (setq vowls--on-type-triggers nil))
  (when vowls--completion-session
    (vowls--completion-abandon vowls--completion-session)
    (setq vowls--completion-session nil))
  (force-mode-line-update))

(defun vowls--buffer-project ()
  "Return the project of the file of the current buffer.
A buffer visiting a non-file URI, like a member of an archive, belongs
to the project whose server sent the URI, or to none when it is unknown."
  (if (vowls--uri-p buffer-file-name)
      (gethash buffer-file-name vowls--uri-projects)
    (or (project-current) (cons 'transient default-directory))))

;;;###autoload
(defun vowls-ensure (&optional interactive)
  "Attach the configured servers to the current buffer.
Close the document on replaced servers.  New servers start and
initialize in the background, so this returns at once.  When
INTERACTIVE is non-nil, signal `user-error' if no server can attach.
A buffer visiting a non-file URI joins the project of the server that
sent it, and gets no server when none did."
  (interactive "p")
  (if (not buffer-file-name)
      (when interactive
        (user-error "[vowls] Buffer %s is not visiting a file" (buffer-name)))
    (let* ((project (vowls--buffer-project))
           (found (and project
                       (let ((default-directory (if (vowls--uri-p buffer-file-name)
                                                    (vowls--project-root project)
                                                  default-directory)))
                         (vowls--lookup major-mode project)))))
      (if (null (cdr found))
          (when interactive
            (if project
                (user-error "[vowls] No server program for %s; check `vowls-server-programs'"
                            major-mode)
              (user-error "[vowls] No server sent %s" buffer-file-name)))
        (setq vowls--language-id (car found))
        (let* ((first-error nil)
               (servers
                (vowls--sort-servers
                 (delq nil
                       (mapcar (lambda (contact)
                                 (condition-case err
                                     (vowls-server-start project contact (car found))
                                   (error
                                    (let ((msg (error-message-string err)))
                                      (unless first-error (setq first-error msg))
                                      (message "%s" msg)
                                      nil))))
                               (cdr found))))))
          (if (null servers)
              (when interactive
                (user-error "%s; check `vowls-server-programs'"
                            (or first-error
                                (format "[vowls] Failed to start server for %s"
                                        major-mode))))
            (dolist (old (copy-sequence vowls--servers))
              (unless (memq old servers)
                (vowls--detach-server old)
                (when (and vowls-autoshutdown (not (vowls--server-buffers old)))
                  (vowls-server-shutdown old))))
            (setq vowls--servers servers)
            (if vowls-mode
                (progn
                  (vowls--diagnostics-setup)
                  (dolist (server servers)
                    (unless (memq server vowls--opened)
                      (vowls--did-open server)
                      (vowls--diagnostics-start server))))
              (vowls-mode 1))))))))

(defun vowls--server-buffers (server)
  "Return the live buffers attached to SERVER, including unopened documents."
  (cl-remove-if-not (lambda (buffer)
                      (memq server (buffer-local-value 'vowls--servers buffer)))
                    (buffer-list)))

(defun vowls--restart-server (server)
  "Start a replacement for SERVER if buffers still reference it."
  (when-let* ((buffers (and vowls-autoreconnect (> vowls-autoreconnect 0)
                            (vowls--server-buffers server))))
    (condition-case err
        (let ((replacement (vowls-server-start (vowls-server-project server)
                                               (vowls-server-contact server)
                                               (vowls-server-language-id server))))
          (message "[vowls] Reconnecting %s" (vowls-server-name server))
          (dolist (buffer buffers)
            (when (buffer-live-p buffer)
              (with-current-buffer buffer
                (when (memq server vowls--servers)
                  (let ((order (mapcar (lambda (s) (if (eq s server) replacement s))
                                       vowls--servers)))
                    (vowls--detach-server server)
                    (setq vowls--servers (delete-dups order)))
                  (vowls--diagnostics-setup)
                  (vowls--did-open replacement)
                  (vowls--diagnostics-start replacement))))))
      (error
       (message "[vowls] Reconnecting %s failed (%s). Use M-x vowls-reconnect"
                (vowls-server-name server) (error-message-string err))))))

(defun vowls--server-exit-event (server event status)
  "Detach SERVER in open buffers after EVENT and reconnect if STATUS was ready."
  (when (eq event 'vowls/exited)
    (when-let* ((buffers (vowls--server-buffers server)))
      (dolist (buffer buffers)
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (vowls--detach-server server t))))
      (when (eq status 'ready)
        (let* ((key (vowls--server-key (vowls-server-project server)
                                      (vowls-server-contact server)))
               (now (float-time))
               (recent (seq-take-while (lambda (time) (< (- now time) 60))
                                       (gethash key vowls--reconnect-attempts))))
          (if (and vowls-autoreconnect (< (length recent) vowls-autoreconnect))
              (progn
                (puthash key (cons now recent) vowls--reconnect-attempts)
                (run-at-time 0.5 nil #'vowls--restart-server server))
            (message "[vowls] %s exited. Use M-x vowls-reconnect"
                     (vowls-server-name server))))))))

(add-hook 'vowls--server-event-functions #'vowls--server-exit-event)

(defun vowls-shutdown (&optional server)
  "Shut SERVER down, or the servers of the current buffer."
  (interactive)
  (dolist (s (if server (list server) (copy-sequence vowls--servers)))
    (remhash (vowls--server-key (vowls-server-project s)
                                (vowls-server-contact s))
             vowls--reconnect-attempts)
    (dolist (buffer (vowls--server-buffers s))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (vowls--detach-server s)
          (when (and vowls-mode (not vowls--servers))
            (vowls-mode -1)))))
    (vowls-server-shutdown s)))

(defun vowls-reconnect ()
  "Restart the servers of the current buffer."
  (interactive)
  (let ((buffers (delete-dups
                  (cons (current-buffer)
                        (cl-loop for s in vowls--servers
                                 append (vowls--server-buffers s))))))
    (vowls-shutdown)
    (run-at-time
     0.5 nil
     (lambda ()
       (dolist (b buffers)
         (when (buffer-live-p b)
           (with-current-buffer b
             (when-let* ((buffer-file-name)
                         (project (vowls--buffer-project)))
               (let ((root (vowls--project-root project)))
                 (maphash (lambda (key _)
                            (when (equal (car key) root)
                              (remhash key vowls--reconnect-attempts)))
                          vowls--reconnect-attempts))
               (vowls-ensure)))))))))


;;; Status

(defvar-local vowls-status--source nil
  "Buffer whose servers and routes the status buffer shows.")

(defvar-keymap vowls-status-mode-map
  :doc "Keymap of `vowls-status-mode'."
  :parent (make-composed-keymap button-buffer-map special-mode-map))

(define-derived-mode vowls-status-mode special-mode "Vowls Status"
  "Major mode showing the servers of vowls and the features they answer."
  (setq-local revert-buffer-function #'vowls-status--refresh)
  (setq header-line-format " g Refresh  RET Open log  q Quit"))

(defun vowls-status--insert-field (name value)
  "Insert a line with the field NAME and VALUE."
  (insert (propertize (format "  %-10s" name) 'face 'shadow) value "\n"))

(defun vowls-status--insert-logs (buffers)
  "Insert buttons opening the live ones of the log BUFFERS."
  (let ((buffers (seq-filter #'buffer-live-p buffers)))
    (if (null buffers)
        (insert "none")
      (dolist (buffer buffers)
        (unless (eq buffer (car buffers)) (insert "  "))
        (insert-text-button
         (if (string-suffix-p " stderr*" (buffer-name buffer)) "[stderr]" "[events]")
         'follow-link t
         'help-echo (buffer-name buffer)
         'action (lambda (_)
                   (if (buffer-live-p buffer)
                       (pop-to-buffer buffer)
                     (user-error "[vowls] The log buffer is gone"))))))
    (insert "\n")))

(defun vowls-status--insert-server (server)
  "Insert the state of SERVER."
  (let ((info (vowls-server-info server)))
    (insert (propertize (vowls-server-name server) 'face 'bold) "\n")
    (vowls-status--insert-field
     "Status" (string-join
               (delq nil (list (symbol-name (vowls-server-status server))
                               (and (vowls-server-busy server) "busy")
                               (cdar (vowls-server-progress server))))
               ", "))
    (when info
      (vowls-status--insert-field
       "Server" (string-join (delq nil (list (plist-get info :name) (plist-get info :version)))
                             " ")))
    (vowls-status--insert-field
     "Project" (abbreviate-file-name (vowls--project-root (vowls-server-project server))))
    (vowls-status--insert-field
     "Encoding" (if (eq (vowls-server-status server) 'starting)
                    "not negotiated"
                  (symbol-name (vowls-server-position-encoding server))))
    (vowls-status--insert-field
     "Features" (if-let* ((features (vowls-server-features server)))
                    (mapconcat #'symbol-name features " ")
                  "all"))
    (vowls-status--insert-field "Priority" (format "%s" (vowls-server-priority server)))
    (vowls-status--insert-field "Buffers" (format "%d" (length (vowls--server-buffers server))))
    (insert (propertize (format "  %-10s" "Logs") 'face 'shadow))
    (vowls-status--insert-logs (vowls--server-log-buffers server))))

(defun vowls-status--insert-routes (source)
  "Insert the servers answering each feature in the buffer SOURCE."
  (insert "\n" (propertize (format "Routing in %s" (buffer-name source)) 'face 'bold) "\n")
  (pcase-dolist (`(,feature . ,_) vowls-feature-capabilities)
    (let ((servers (with-current-buffer source (vowls--feature-route feature))))
      (insert (format "  %-22s" feature)
              (if servers
                  (mapconcat #'vowls-server-name servers ", ")
                (propertize "none" 'face 'shadow))
              "\n"))))

(defun vowls-status--refresh (&rest _)
  "Redraw the status buffer."
  (let* ((source (and (buffer-live-p vowls-status--source) vowls-status--source))
         (attached (and source (buffer-local-value 'vowls--servers source)))
         (servers (append attached (seq-difference (vowls-servers) attached #'eq)))
         (shown (mapcan #'vowls--server-log-buffers (copy-sequence servers)))
         (inhibit-read-only t)
         (position (point))
         failed)
    (erase-buffer)
    (unless servers
      (insert "No servers.  Use M-x vowls-ensure in a file to start them.\n"))
    (dolist (server servers)
      (unless (eq server (car servers)) (insert "\n"))
      (vowls-status--insert-server server))
    (when attached
      (vowls-status--insert-routes source))
    (maphash (lambda (key buffers)
               (when-let* ((buffers (seq-difference (seq-filter #'buffer-live-p buffers)
                                                    shown #'eq)))
                 (push (cons key buffers) failed)))
             vowls--exited-buffers)
    (when failed
      (insert "\n" (propertize "Logs of failed servers" 'face 'bold) "\n")
      (pcase-dolist (`((,root . ,contact) . ,buffers) failed)
        (insert (format "  %s in %s  " (file-name-nondirectory (car contact))
                        (abbreviate-file-name root)))
        (vowls-status--insert-logs buffers)))
    (goto-char (min position (point-max)))))

;;;###autoload
(defun vowls-status ()
  "Show the running servers and which of them answer the current buffer."
  (interactive)
  (let ((source (current-buffer))
        (buffer (get-buffer-create "*Vowls Status*")))
    (with-current-buffer buffer
      (unless (derived-mode-p 'vowls-status-mode)
        (vowls-status-mode))
      (unless (eq source buffer)
        (setq vowls-status--source source))
      (vowls-status--refresh))
    (pop-to-buffer buffer)))

(defun vowls-unload-function ()
  "Stop vowls in all buffers for `unload-feature'."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (bound-and-true-p vowls-mode) (vowls-mode -1))))
  (mapc #'vowls-server-shutdown (vowls-servers))
  (remove-hook 'vowls--server-event-functions #'vowls--server-exit-event)
  nil)

(provide 'vowls)

;;; vowls.el ends here
