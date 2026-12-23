;; -*- lexical-binding: t -*-

;;
;; Copyright (C) 2026 Ha-Duong Nguyen (@cmpitg)
;;
;; This project is free software: you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by the Free
;; Software Foundation, either version 3 of the License, or (at your option)
;; any later version.
;;
;; This project is distributed in the hope that it will be useful, but WITHOUT
;; ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
;; FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License for
;; more details.
;;
;; You should have received a copy of the GNU General Public License along
;; with this program.  If not, see <http://www.gnu.org/licenses/>.
;;

(use-package svg-line
  :ensure (:host github :repo "chiply/svg-line"))

(with-eval-after-load "svg-line"
  (defun ~acme-tags/get-tag-path ()
    "Gets the current project tag file path."
    (concat (~get-current-project-root) ".acme-tags"))

  (defun ~acme-tags/-tag-from-file-to-svg-line-seg (tag-ht)
    "Builds SVG line seg using a tag hashtable."
    (lexical-let ((txt (gethash "text" tag-ht))
                  (typ (gethash "type" tag-ht))
                  (exe (gethash "exec" tag-ht)))
      (when (and (not (string-empty-p typ))
                 (not (string-empty-p txt)))
        (svg-line-seg (concat txt " ")
                      :id (make-symbol (concat "~acme-tag/tag/" typ))
                      :action #'(lambda ()
                                  (interactive)
                                  (let ((default-directory (~get-current-project-root)))
                                    (pcase typ
                                      ("|sh" (~exec-sh| exe))
                                      ("sh" (~exec-sh exe))
                                      ("sh>" (~exec-sh> exe))
                                      ("sh<" (~exec-sh< exe))
                                      ("sh-term" (~exec-in-term-emu exe))
                                      ("emacs" (~eval-string exe)))))))))

  (defvar *~acme-tags/conditional-line-seqs* nil
    "Current conditional tags, typically loaded by calling `~acme-tags/load-tag-file!'")
  (defun ~acme-tags/load-tag-file! (&optional tag-path)
    "Loads tags into `*~acme-tags/conditional-line-seqs*'."
    (interactive)
    (lexical-let*
        ((tag-path (or tag-path (~acme-tags/get-tag-path)))
         (tag-hts (if (f-exists? tag-path)
                      (thread-first
                        (~exec-sh `("hchc" "emacs" "acme-tags" "read-file"
                                    "--format" "json" ,tag-path))
                        json-parse-string)
                    []))
         (line-seqs (loop for tag-ht across tag-hts
                          collect (~acme-tags/-tag-from-file-to-svg-line-seg tag-ht))))
      (setq *~acme-tags/conditional-line-seqs* line-seqs)))

  (defun ~acme-tags/build-row-path ()
    "Builds the row with the current file path."
    (list
     :left
     (list
      (svg-line-seg
       (buffer-file-name)
       :id '~acme-tags/tag//buffer-file-name
       :help "Copy full path"
       :action #'(lambda ()
                   (interactive)
                   (kill-new buffer-file-name)
                   (message "Path %s copied to clipboard" buffer-file-name))
       :action-help "copy full path")
      (svg-line-seg
       " load-tags "
       :id '~acme-tags/tag/load-tags
       :help "Load conditional tags from PROJECT_ROOT/.acme-tags"
       :action #'(lambda ()
                   (interactive)
                   (dlet ((*~acme-tags/load-tag?* t))
                     (~acme-tags/load-tag-file!))
                   (message "Tag file loaded!"))
       :action-help "load tags")
      (svg-line-seg
       "edit-tags "
       :id '~acme-tags/tag/edit-tags
       :help "Edit the tag file at PROJECT_ROOT/.acme-tags"
       :action #'(lambda ()
                   (interactive)
                   (find-file (~acme-tags/get-tag-path)))
       :action-help "load tags"))))

  (defun ~acme-tags/build-row-utils ()
    "Builds the utility row."
    (list
     :left
     (list
      (svg-line-seg
       "-b "
       :id '~acme-tags/tag/-b
       :help "kill-current-buffer"
       :action #'kill-current-buffer
       :action-help "kill current buffer")
      (svg-line-seg
       "B "
       :id '~acme-tags/tag/B
       :help "~show-buffer-chooser"
       :action #'~show-buffer-chooser
       :action-help "show buffer chooser")
      (svg-line-seg
       "-w "
       :id '~acme-tags/tag/-w
       :help "~delete-window"
       :action #'~delete-window
       :action-help "delete current window")
      (svg-line-seg
       "w→ "
       :id '~acme-tags/tag/w→
       :help "split-window-horizontally"
       :action #'split-window-horizontally
       :action-help "split window horizontally, to the right")
      (svg-line-seg
       "w↓ "
       :id '~acme-tags/tag/w↓
       :help "split-window-vertically"
       :action #'split-window-vertically
       :action-help "split window vertically, below")
      (svg-line-seg
       "⇌ "
       :id '~acme-tags/tag/⇌
       :help "~transpose-windows"
       :action #'~transpose-windows
       :action-help "transpose windows")
      (svg-line-seg
       "term "
       :id '~acme-tags/tag/term
       :help "~open-term-emu"
       :action #'~open-term-emu
       :action-help "open a terminal emulator on the current project dir")
      (svg-line-seg
       "<> "
       :id '~acme-tags/tag/<>
       :help "er/expand-region"
       :action #'er/expand-region
       :action-help "expand current region")
      (svg-line-seg
       "un "
       :id '~acme-tags/tag/un
       :help "undo"
       :action #'undo
       :action-help "undo")
      (svg-line-seg
       "vun "
       :id '~acme-tags/tag/vun
       :help "vundo"
       :action #'vundo
       :action-help "tree-undo")
      (svg-line-seg
       "dup "
       :id '~acme-tags/tag/dup
       :help "~duplicate-line-or-region"
       :action #'~duplicate-line-or-region
       :action-help "duplicate line or region")
      (svg-line-seg
       "✂ "
       :id '~acme-tags/tag/✂
       :help "cua-cut-region"
       :action #'cua-cut-region
       :action-help "cut current region")
      (svg-line-seg
       "copy "
       :id '~acme-tags/tag/copy
       :help "cua-copy-region"
       :action #'cua-copy-region
       :action-help "copy current region")
      (svg-line-seg
       "paste "
       :id '~acme-tags/tag/paste
       :help "cua-paste"
       :action #'cua-paste
       :action-help "paste")
      (svg-line-seg
       "join "
       :id '~acme-tags/tag/join
       :help "~join-with-next-line"
       :action #'~join-with-next-line
       :action-help "join with next line")
      (svg-line-seg
       "align-regexp "
       :id '~acme-tags/tag/align-regexp
       :help "align-regexp"
       :action #'align-regexp
       :action-help "align-regexp")
      (svg-line-seg
       ")> "
       :id '~acme-tags/tag/right-parens>
       :help "clojure-align"
       :action #'sp-forward-slurp-sexp
       :action-help "Clojure-align")
      (svg-line-seg
       "landing "
       :id '~acme-tags/tag/landing
       :help "~visit-landing"
       :action #'~visit-landing
       :action-help "visit the landing page")
      (svg-line-seg
       "+ "
       :id '~acme-tags/tag/+
       :help "text-scale-increase"
       :action #'text-scale-increase
       :action-help "zoom in")
      (svg-line-seg
       "- "
       :id '~acme-tags/tag/-
       :help "text-scale-decrease"
       :action #'text-scale-decrease
       :action-help "zoom out"))))

  (defun ~acme-tags/build-row-conditional ()
    "Builds the conditional row with an optional path to the tag file.
TODO: Describe the tag building from file"
    (let* ((default-line-seqs (list
                               (when (derived-mode-p 'org-mode)
                                 (svg-line-seg
                                  "src-edit "
                                  :id '~acme-tags/tag/src-edit
                                  :help "org-edit-src-code"
                                  :action #'org-edit-src-code
                                  :action-help "edit the current src block"))
                               (when (derived-mode-p 'org-mode)
                                 (svg-line-seg
                                  "src-ok "
                                  :id '~acme-tags/tag/src-ok
                                  :help "org-edit-src-exit"
                                  :action #'org-edit-src-exit
                                  :action-help "finish editing the current src block"))
                               (when (derived-mode-p 'org-mode)
                                 (svg-line-seg
                                  "src-tangle "
                                  :id '~acme-tags/tag/src-tangle
                                  :help "org-babel-tangle"
                                  :action #'org-babel-tangle
                                  :action-help "tangle current Org file"))
                               (when (derived-mode-p 'clojure-mode)
                                 (svg-line-seg
                                  "clj-align "
                                  :id '~acme-tags/tag/clj-align
                                  :help "clojure-align"
                                  :action #'clojure-align
                                  :action-help "Clojure-align")))))
      (list
       :left (cl-concatenate 'list default-line-seqs *~acme-tags/conditional-line-seqs*))))

  (svg-line-define
   '~acme-tags/header-line
   :target 'header-line
   :layout 'lines
   :content
   #'(lambda ()
       (let ((row-file-path (~acme-tags/build-row-path))
             (row-utils (~acme-tags/build-row-utils))
             (row-conditional-utils (~acme-tags/build-row-conditional)))
         (list row-file-path
               row-utils
               row-conditional-utils)))
   :background (lambda () "#e7edf6")
   :foreground (lambda () "#2a4d77")
   :font "Roboto"
   :font-size 17
   :char-advance-ratio 0.5)

  ;; (De)activation with
  (svg-line-activate '~acme-tags/header-line)
  ;; (svg-line-deactivate '~acme-tags/header-line)
  )

(provide 'rmacs:config-acme-tags)
