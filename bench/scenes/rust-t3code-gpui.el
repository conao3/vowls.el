;;; rust-t3code-gpui.el --- Scenes on conao3/rust-t3code-gpui  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Naoya Yamashita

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

;; Scenes replayed by bench.el on conao3/rust-t3code-gpui at the commit
;; pinned in bench/vowls-bench.  The anchors are regexps that match that
;; commit.

;;; Code:

(defconst vowls-bench-terminal "crates/t3code-gpui/src/terminal.rs")
(defconst vowls-bench-composer "crates/t3code-gpui/src/app/composer.rs")
(defconst vowls-bench-focus-anchor
  "pub fn focus(&self, window: &mut Window, cx: &mut Context<Self>) {")

(defvar vowls-bench-first-file (cons vowls-bench-terminal nil))

(defun vowls-bench--typing-round (i)
  "Return steps for the I-th block of statements typed in `focus'."
  (append
   (vowls-bench-type (format "let a%d = self.layout.active;\nlet n%d = cx." i i))
   (list (cons 1.0 (vowls-bench-key ?n)) (cons 0.12 (vowls-bench-key ?o))
         (cons 1.0 (vowls-bench-key 'return)))
   (vowls-bench-type (format ";\nlet w%d = window." i))
   (list (cons 1.0 (vowls-bench-key ?f)) (cons 0.12 (vowls-bench-key ?o))
         (cons 1.0 (vowls-bench-key 'return)))
   (vowls-bench-type (format ";\nlet s%d = Ar" i))
   (list (cons 1.0 (vowls-bench-key 'return)))
   (vowls-bench-type (format ";\nlet c%d = self.views.len() + self.subscriptions.len();\n" i))))

(defun vowls-bench-scene-typing ()
  "Type two blocks of statements, accepting a completion at each pause."
  (append
   (list (cons 0.5 (vowls-bench-visit vowls-bench-terminal (regexp-quote vowls-bench-focus-anchor)))
         (cons 0.5 (vowls-bench-key 'return)))
   (vowls-bench--typing-round 1)
   (vowls-bench--typing-round 2)))

(defun vowls-bench-scene-navigation ()
  "Jump to a definition and back, list the references of a project function, move by lines."
  (append
   (list (cons 0.5 (vowls-bench-visit vowls-bench-terminal (regexp-quote "filter_map(|id| terminal_number")))
         (cons 0.3 (vowls-bench-key ?\C-b))
         (cons 0.5 (vowls-bench-start-operation "definition"))
         (cons 0.0 (vowls-bench-key ?\M-.))
         (cons 2.0 (vowls-bench-key ?\M-,))
         (cons 1.0 (vowls-bench-visit vowls-bench-terminal (regexp-quote "fn reconcile")))
         (cons 0.3 (vowls-bench-start-operation "references-local"))
         (cons 0.0 (vowls-bench-key ?\M-?))
         (cons 3.0 (vowls-bench-call #'vowls-bench-close-xref))
         (cons 0.5 (vowls-bench-visit vowls-bench-terminal (regexp-quote "fn reconcile"))))
   (cl-loop repeat 20 collect (cons 0.15 (vowls-bench-key ?\C-n)))))

(defun vowls-bench-scene-type-during-references ()
  "List the references of std's `HashMap::get' and keep typing without waiting."
  (append
   (list (cons 0.5 (vowls-bench-visit vowls-bench-terminal (regexp-quote "self.views.get")))
         (cons 0.3 (vowls-bench-key ?\C-b))
         (cons 0.5 (vowls-bench-start-operation "references-std"))
         (cons 0.0 (vowls-bench-key ?\M-?))
         (cons 0.0 (vowls-bench-expect-text "let total = 1 + 2 + 3 + 4 + 5 + 6 + 7;"))
         (cons 0.3 (vowls-bench-key ?\C-e))
         (cons 0.12 (vowls-bench-key 'return)))
   (vowls-bench-type "let total = 1 + 2 + 3 + 4 + 5 + 6 + 7;")))

(defun vowls-bench-scene-type-during-format ()
  "Format a 3,000 line file and keep typing at its end without waiting.
One unformatted line is inserted at the top first, so the end of the
scene can tell whether the formatting was applied."
  (append
   (list (cons 0.5 (vowls-bench-visit vowls-bench-composer))
         (cons 3.0 (vowls-bench-insert-unformatted "fn  bench_format ( )  {  }" "fn bench_format() {}"))
         (cons 0.0 (vowls-bench-key ?\M->))
         (cons 0.0 (vowls-bench-expect-text "fn bench_typing() { let x = 1 + 2; }"))
         (cons 0.5 (vowls-bench-key 'f5))
         (cons 0.12 (vowls-bench-key 'return)))
   (vowls-bench-type "fn bench_typing() { let x = 1 + 2; }")))

(defun vowls-bench-scene-scroll ()
  "Page through a 3,000 line file and jump to both ends."
  (append
   (list (cons 0.5 (vowls-bench-visit vowls-bench-composer))
         (cons 0.0 (vowls-bench-key ?\M-<)))
   (cl-loop repeat 25 collect (cons 0.15 (vowls-bench-key ?\C-v)))
   (list (cons 0.5 (vowls-bench-key ?\M->))
         (cons 1.0 (vowls-bench-key ?\M-<)))))

(setq vowls-bench-scenes
      ;; The references scene is last, because the server may go on
      ;; searching after its client gave up.
      (list (list "typing" #'vowls-bench-scene-typing "default" "aggressive")
            (list "navigation" #'vowls-bench-scene-navigation)
            (list "type-during-format" #'vowls-bench-scene-type-during-format)
            (list "scroll" #'vowls-bench-scene-scroll)
            (list "type-during-references" #'vowls-bench-scene-type-during-references)))

(setq vowls-bench-warm-up-function
      (lambda ()
        "Run one completion so the first one of the server is not measured."
        (with-current-buffer (find-buffer-visiting (expand-file-name vowls-bench-terminal vowls-bench-target))
          (save-excursion
            (goto-char (point-min))
            (re-search-forward (regexp-quote vowls-bench-focus-anchor))
            (end-of-line)
            (let ((beg (point)))
              (insert "\nlet n = cx.n")
              (let* ((t0 (float-time))
                     (r (run-hook-with-args-until-success 'completion-at-point-functions))
                     (n (and r (length (all-completions "" (nth 2 r))))))
                (vowls-bench-record 'warm-up :candidates (or n :null)
                                    :elapsed (* 1000 (- (float-time) t0))))
              (delete-region beg (point))
              (set-buffer-modified-p nil))))))

;;; rust-t3code-gpui.el ends here
