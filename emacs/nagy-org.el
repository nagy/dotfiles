;;; nagy-org.el --- My org config -*- lexical-binding: t; -*-
;; Package-Requires: ((emacs "30.1") ascii-art-to-unicode org-ref orgit nagy-use-package)

(require 'general)

;; NIX-EMACS-PACKAGE: org
(use-package org
  :commands (find-file-org)
  :custom
  (org-image-actual-width 1200)
  (org-todo-keywords '((sequence "WAITING" "TODO" "DONE")
                       (sequence "TO-WATCH" "WATCHING" "DONE")))
  (org-confirm-babel-evaluate nil)
  (org-tags-column -77)
  (org-startup-indented nil)
  ;; (org-src-preserve-indentation nil)
  (org-edit-src-content-indentation 0)
  (org-modules nil)
  (org-return-follows-link t)
  ;; (org-hide-drawer-startup t)
  ;; (org-cycle-hide-drawer-startup nil)
  (org-export-with-smart-quotes t)
  (org-link-descriptive t)
  ;; (org-startup-align-all-tables t)
  (org-hide-emphasis-markers t)
  :hook
  (org-mode-hook . visual-line-mode)
  :config
  (defun find-file-org ()
    (interactive)
    (find-file (format "%s/TODOs.org" org-directory)))
  ;; (with-eval-after-load 'info
  ;;   (add-to-list 'Info-url-alist '("org" . "https://orgmode.org/manual/%e.html")))
  :bind
  ("H-M-o" . org-mode)
  ("C-ø" . org-store-link)
  ("M-ø" . org-insert-last-stored-link)
  ("s-ø" . find-file-org)
  ("<XF86Copy>" . org-open-at-point-global)
  (:map org-mode-map
        ("H-j"   . org-next-visible-heading)
        ("H-k"   . org-previous-visible-heading)
        ("H-s-n" . org-narrow-to-subtree)
        ("H-h"   . org-info-find-node)
        ("s-."   . org-ctrl-c-ctrl-c)
        ("<key-chord> f j" . org-ctrl-c-ctrl-c)
        ("M-ŋ" . org-update-all-dblocks)
        ("C-H-#" . org-edit-special)
        ("A-s-j" . org-edit-special)
        ("M-j" . org-move-subtree-down)
        ("M-k" . org-move-subtree-up)
        ("H-." . org-timestamp)
        ("H-," . org-todo)
        ("H-q" . org-set-tags-command)
        ("H-E" . org-export-dispatch)
        ("C-M-l" . org-toggle-link-display))
  :general
  (:states 'normal :keymaps 'org-mode-map
           "ŋ" #'org-update-all-dblocks
           "RET" #'org-return
           "r" #'org-cycle))

(define-auto-insert
  '("\\.org\\'" . "Org skeleton")
  '("Short description: "
    "#+title:      Document Title" \n
    "#+date:       " (format-time-string (org-time-stamp-format 'with-time 'inactive)
                                         (current-time))
    \n
    "#+author:     " user-full-name \n
    "#+email:      " user-mail-address \n
    "#+options:    toc:nil email:t date:t f:nil" \n
    "#+language:   de" \n
    "#+identifier: " \n
    \n
    "* First Headline" \n
    \n))


(defun find-file-directory-org ()
  (interactive)
  (find-file "README.org"))

(require 'dired)
(keymap-set dired-mode-map "H-M-o" #'find-file-directory-org)

;; THIS MAKES EMACS SEGFAULT!!
;; Might have something todo with the font ?
;; ;; NIX-EMACS-PACKAGE: org-superstar
;; (use-package org-superstar
;;   :hook
;;   (org-mode-hook . org-superstar-mode)
;;   :custom
;;   (org-superstar-leading-bullet ""))

;; This may soon be built in via `org-inside`
;; NIX-EMACS-PACKAGE: org-appear
(use-package org-appear
  :disabled
  :after org
  :custom
  (org-hide-emphasis-markers t)
  (org-appear-autolinks t)
  (org-appear-autokeywords t)
  (org-appear-autoentities t)
  (org-appear-autosubmarkers t))

(use-package org-src
  :bind
  (:map org-src-mode-map
        ([remap save-kill-buffer] . org-edit-src-exit)
        ([remap kill-this-buffer] . org-edit-src-abort)
        ([remap nagy-kill-this-buffer] . org-edit-src-abort)
        ("H-s-e" . org-babel-tangle)))

;; (use-package ox
;;   :defer t
;;   :preface
;;   (declare-function nagy-replace-switch-to-buffer-other-window "nagy-use-package")
;;   :config
;;   ;; (advice-add 'org-export-to-buffer :around #'nagy-replace-switch-to-buffer-other-window)
;;   )

(use-package ox-latex
  :defer t
  :config
  (add-to-list 'org-latex-classes
               '("dinbrief"
                 "\\documentclass{dinbrief}"
                 ("\\section{%s}" . "\\section*{%s}")
                 ("\\subsection{%s}" . "\\subsection*{%s}")
                 ("\\subsubsection{%s}" . "\\subsubsection*{%s}")
                 ("\\paragraph{%s}" . "\\paragraph*{%s}")
                 ("\\subparagraph{%s}" . "\\subparagraph*{%s}"))))

;; NIX-EMACS-PACKAGE: mermaid-mode
(use-package mermaid-mode
  :general
  (:states 'normal :keymaps 'mermaid-mode-map
           "ö" #'mermaid-compile-buffer))

(use-package markdown-ts-mode
  :defer t
  :mode "\\.md$"
  :custom
  (markdown-ts-hide-markup t)
  :bind
  ("H-M-m" . markdown-ts-mode))

;; (add-to-list 'major-mode-remap-alist '(markdown-mode . markdown-ts-mode))

(defun find-file-directory-markdown ()
  (interactive)
  (find-file "README.md"))

(require 'dired)
(keymap-set dired-mode-map "H-M-m" #'find-file-directory-markdown)

(use-package org-agenda
  :defer t
  :config
  (setq org-agenda-window-setup 'current-window)
  (setq org-agenda-files nil))

(use-package org-element
  :defer t
  :config
  (setq org-element-use-cache nil)
  (setq org-element-cache-persistent nil))

(use-package ol
  :commands (org-link-expand-abbrev browse-url-interactive-arg)
  :preface
  (defun browse-url--org-link (url &optional _new-window)
    (interactive (browse-url-interactive-arg "URL: "))
    (browse-url (org-link-expand-abbrev url)))
  :custom
  (org-link-frame-setup
   '((file . find-file)))
  (org-link-abbrev-alist
   '(("gh" . "https://github.com/")
     ("gl" . "https://gitlab.com/")
     ("hf" . "https://huggingface.co/")
     ("crate" . "https://crates.io/crates/")
     ("pypi" . "https://pypi.org/project/")
     ("npm" . "https://www.npmjs.com/package/")
     ("w" . "https://en.wikipedia.org/wiki/")
     ("wiki" . "https://en.wikipedia.org/wiki/"))))


;; NIX-EMACS-PACKAGE: orglink
;; https://github.com/tarsius/orglink
(use-package orglink
  :defer t)


(with-eval-after-load 'thingatpt
  (add-to-list 'thing-at-point-uri-schemes "gh:")
  (add-to-list 'thing-at-point-uri-schemes "gl:")
  (add-to-list 'thing-at-point-uri-schemes "npm:")
  (add-to-list 'thing-at-point-uri-schemes "pypi:"))

(with-eval-after-load 'browse-url
  (add-to-list 'browse-url-default-handlers '("\\`gh:" . browse-url--org-link))
  (add-to-list 'browse-url-default-handlers '("\\`gl:" . browse-url--org-link))
  (add-to-list 'browse-url-default-handlers '("\\`npm:" . browse-url--org-link))
  (add-to-list 'browse-url-default-handlers '("\\`pypi:" . browse-url--org-link)))


;; NIX-EMACS-PACKAGE: outorg
(use-package outorg
  :defer t
  :custom
  (outorg-edit-buffer-persistent-message nil)
  :preface
  (declare-function nagy-replace-switch-to-buffer-other-window "nagy-use-package")
  (declare-function nagy-replace-split-window-sensibly "nagy-use-package")
  :config
  (advice-add 'outorg-edit-as-org :around #'nagy-replace-switch-to-buffer-other-window)
  (advice-add 'outorg-edit-as-org :around #'nagy-replace-split-window-sensibly)
  :init
  (nagy-same-window "^\\*outorg-edit-buffer\\*"))


;; NIX-EMACS-PACKAGE: outshine
(use-package outshine
  :defer t)


;; ;; NIX-EMACS-PACKAGE: org-pretty-table
;; (use-package org-pretty-table
;;   :defer t
;;   :hook
;;   (org-mode-hook . org-pretty-table-mode))


;; NIX-EMACS-PACKAGE: denote
(use-package denote
  :commands (nagy-disable-auto-insert-mode)
  :defer t
  ;; :custom
  ;; (denote-rename-confirmations nil)
  ;; :config
  ;; (denote-rename-buffer-mode)
  :bind
  ("H-M-d" . denote)
  ;; :hook
  ;; (dired-mode-hook . denote-dired-mode)
  :config
  (defun nagy-disable-auto-insert-mode (orig-fun &rest args)
    (if auto-insert-mode
        (progn (auto-insert-mode -1)
               (apply orig-fun args)
               (auto-insert-mode 1))
      (apply orig-fun args)))
  (advice-add 'denote :around #'nagy-disable-auto-insert-mode)
  (with-eval-after-load 'nagy-dired     ; to wait for drfl-mode
    (add-hook 'dired-mode-hook #'denote-dired-mode)))


;; NIX-EMACS-PACKAGE: org-transclusion
(use-package org-transclusion
  :defer t)

;; NIX-EMACS-PACKAGE: org-jxl-images
(use-package org-jxl-images
  :defer t
  :hook
  (org-mode-hook . org-jxl-inline-mode))

;; NIX-EMACS-PACKAGE: org-tidy
(use-package org-tidy
  :defer t)
;; :custom
;; (org-tidy-properties-style 'invisible))

;; NIX-EMACS-PACKAGE: org-modern
(use-package org-modern
  :defer t)

;; NIX-EMACS-PACKAGE: page-break-lines
(use-package page-break-lines
  :diminish page-break-lines-mode
  :commands (global-page-break-lines-mode)
  :custom-face
  (page-break-lines ((t (:inherit parenthesis :foreground unspecified))))
  :custom
  (page-break-lines-modes '(emacs-lisp-mode lisp-mode scheme-mode compilation-mode
                                            outline-mode help-mode text-mode conf-mode
                                            forth-mode))
  :config
  (global-page-break-lines-mode 1))

;; https://github.com/alberti42/pretty-tables.el
;; One Nix package holds `pretty-tables', `pretty-tables-for-org' and
;; `pretty-tables-for-markdown'.
;; NIX-EMACS-PACKAGE: pretty-tables
(use-package pretty-tables
  :defer t
  :commands (pretty-tables-define-mode)
  :custom
  ;; Maximum table width.  Nil means `fill-column'.
  (pretty-tables-width nil)
  (pretty-tables-min-column-width 8)
  (pretty-tables-stripe-rows t))

(use-package pretty-tables-for-org
  :defer t
  :commands (pretty-tables-for-org-mode)
  :hook
  (org-mode-hook . pretty-tables-for-org-mode))

(use-package pretty-tables-for-markdown
  :defer t
  :commands (pretty-tables-for-markdown-mode)
  :hook
  (markdown-ts-mode-hook . pretty-tables-for-markdown-mode))

(provide 'nagy-org)
;;; nagy-org.el ends here
