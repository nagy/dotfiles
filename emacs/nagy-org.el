;;; nagy-org.el --- My org config -*- lexical-binding: t; -*-
;; Package-Requires: ((emacs "30.1") ascii-art-to-unicode org-ref orgit nagy-use-package)

(require 'general)

(eval-when-compile (require 'org))
(eval-when-compile (require 'org-indent))
(declare-function org-fill-paragraph "org")
(declare-function org-element-map "org-element")
(declare-function org-element-parse-buffer "org-element")
(declare-function org-element-property "org-element-ast")
(declare-function org-element-type "org-element-ast")
(declare-function markdown-ts--adaptive-fill "markdown-ts-mode")

(set-face-attribute 'variable-pitch nil
                    :family "IBM Plex Sans"
                    :height 1.05)

(defun nagy-prose-font-setup ()
  "Use variable pitch for prose and keep code and tables fixed pitch."
  (variable-pitch-mode 1)
  (dolist (face (if (eq major-mode 'markdown-ts-mode)
                    '(markdown-ts-code-block-markup-hidden)
                  '(org-code
                    org-verbatim
                    org-block
                    org-block-begin-line
                    org-block-end-line
                    org-inline-src-block
                    org-table
                    org-table-row
                    org-table-header
                    org-formula)))
    (face-remap-add-relative face 'fixed-pitch)))

(defun nagy-markdown-ts--adaptive-fill ()
  "Return Markdown fill prefix with `fixed-pitch' face."
  (when-let* ((prefix (markdown-ts--adaptive-fill)))
    (propertize prefix 'face 'fixed-pitch)))

(defun nagy-markdown-ts--adaptive-fill-setup ()
  "Use fixed-pitch Markdown fill prefixes."
  (setq-local adaptive-fill-function #'nagy-markdown-ts--adaptive-fill))

(defvar-local nagy-org--keyword-align-width-cache nil)
(defvar-local nagy-org--keyword-align-target '(0))

(defun nagy-org--indent-lists-only ()
  (setq-local org-indent--text-line-prefixes
              (make-vector org-indent--deepest-level ""))
  (setq-local org-indent--heading-line-prefixes
              (make-vector org-indent--deepest-level ""))
  (setq-local org-indent--inlinetask-line-prefixes
              (make-vector org-indent--deepest-level "")))

(defun nagy-org--keyword-align-env-key ()
  "Return font and face state affecting keyword alignment."
  (let* ((modern (bound-and-true-p org-modern-mode))
         (keyword-option (and modern (bound-and-true-p org-modern-keyword))))
    (list (eq keyword-option t)
          (and (stringp keyword-option) keyword-option)
          (bound-and-true-p buffer-face-mode)
          (bound-and-true-p buffer-face-mode-face)
          (and (boundp 'text-scale-mode-amount) text-scale-mode-amount)
          (face-attribute 'variable-pitch :family)
          (face-attribute 'variable-pitch :height)
          (face-attribute 'fixed-pitch :family)
          (face-attribute 'org-meta-line :family)
          (face-attribute 'org-document-info-keyword :family)
          (face-attribute 'org-meta-line :inherit)
          (face-attribute 'org-document-info-keyword :inherit)
          (face-attribute 'default :family)
          (face-attribute 'default :height)
          (bound-and-true-p custom-enabled-themes)
          (frame-char-width)
          (frame-char-height))))

(defun nagy-org--keyword-align-update (&optional check-tick)
  "Update keyword alignment target if font state or keywords changed.
When CHECK-TICK is non-nil, also recompute when buffer text changed."
  (let* ((env (nagy-org--keyword-align-env-key))
         (tick (buffer-chars-modified-tick))
         (cache nagy-org--keyword-align-width-cache))
    (when (or (null cache)
              (not (equal env (nth 0 cache)))
              (and check-tick (not (equal tick (nth 1 cache)))))
      (let* ((hide (nth 0 env))
             (replacement (nth 1 env))
             (width 0))
        (save-excursion
          (goto-char (point-min))
          (while (re-search-forward "^[ \t]*\\(#\\+\\)\\([^ \t\n:]+\\):" nil t)
            (let* ((name (match-string-no-properties 2))
                   (face (if (member (downcase name)
                                     '("title" "subtitle" "author" "email" "date"))
                             'org-document-info-keyword
                           'org-meta-line))
                   (prefix (concat
                            (buffer-substring-no-properties (match-beginning 0)
                                                            (match-beginning 1))
                            (cond
                             (hide name)
                             (replacement (concat replacement name))
                             (t (concat (match-string-no-properties 1) name)))
                            ":")))
              (setq width (max width
                               (string-pixel-width
                                (propertize (concat prefix " ") 'face face)
                                (current-buffer)))))))
        (setq nagy-org--keyword-align-width-cache (list env tick width))
        (setq nagy-org--keyword-align-target (list width))))
    nagy-org--keyword-align-target))

(defun nagy-org--keyword-align-pre-redisplay (_window)
  "Refresh keyword alignment after font or frame changes."
  (nagy-org--keyword-align-update))

(defun nagy-org--keyword-align-setup ()
  "Initialize keyword alignment in the current Org buffer."
  (nagy-org--keyword-align-update)
  (add-hook 'pre-redisplay-functions #'nagy-org--keyword-align-pre-redisplay nil t))

(defun nagy-org--unfontify-keyword-align (beg end)
  "Remove keyword alignment display properties between BEG and END."
  (let ((pos (text-property-any beg end 'nagy-org-keyword-align t)))
    (while pos
      (let ((next (next-single-property-change pos 'nagy-org-keyword-align nil end)))
        (remove-list-of-text-properties pos next '(nagy-org-keyword-align display))
        (setq pos (text-property-any next end 'nagy-org-keyword-align t))))))

(defun nagy-org-fill-paragraphs ()
  "Fill all paragraph elements in the current Org buffer."
  (declare (modes org-mode))
  (interactive)
  (unless (derived-mode-p 'org-mode)
    (user-error "This command only works in Org mode"))
  (org-with-wide-buffer
   (let ((paragraphs (org-element-map (org-element-parse-buffer)
                        'paragraph #'identity)))
     (dolist (el (nreverse paragraphs))
       (goto-char (org-element-property :begin el))
       (org-fill-paragraph)))))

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
  (org-indent-mode-turns-on-hiding-stars nil)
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
  (org-mode . visual-line-mode)
  (org-mode . nagy-prose-font-setup)
  (org-mode . nagy-org--keyword-align-setup)
  :config
  ;; Keep list bullets and indentation fixed-pitch so wrapped lines align.
  (font-lock-add-keywords
   'org-mode
   '(("^\\(?:[ \t]*\\(?:[-+]\\|[0-9]+[.)]\\)[ \t]+\\|[ \t]+\\*[ \t]+\\|[ \t]+\\)"
      0 'fixed-pitch prepend)))
  (advice-add 'org-unfontify-region :before #'nagy-org--unfontify-keyword-align)
  (add-hook 'org-indent-mode-hook #'nagy-org--indent-lists-only)
  ;; Align #+keyword: values to the widest keyword prefix in the buffer.
  (font-lock-add-keywords
   'org-mode
   '(("^[ \t]*\\(#\\+\\)\\([^ \t\n:]+\\):\\([ \t]+\\)"
      (3 (progn
           (nagy-org--keyword-align-update t)
           (list 'face nil
                 'nagy-org-keyword-align t
                 'display
                 '(space :align-to nagy-org--keyword-align-target))))))
   t)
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
        ("H-j" . org-next-visible-heading)
        ("H-k" . org-previous-visible-heading)
        ("H-s-n" . org-narrow-to-subtree)
        ("H-h" . org-info-find-node)
        ("s-." . org-ctrl-c-ctrl-c)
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
;;   (org-mode . org-superstar-mode)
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
        ("H-s-e" . org-babel-tangle))
  :config
  (add-to-list 'org-src-lang-modes '("json" . json-ts))
  (add-to-list 'org-src-lang-modes '("rust" . rust-ts))
  (add-to-list 'org-src-lang-modes '("nix" . nix-ts)))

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
  :hook
  (markdown-ts-mode . nagy-prose-font-setup)
  (markdown-ts-mode . nagy-markdown-ts--adaptive-fill-setup)
  :bind
  ("H-M-m" . markdown-ts-mode)
  :config
  ;; Keep list markers, indentation, and wrap prefixes fixed-pitch so wrapped
  ;; lines align in variable-pitch prose.
  (font-lock-add-keywords
   'markdown-ts-mode
   '(("^\\(?:[ \t]*\\(?:[-+*]\\|[0-9]+[.)]\\)[ \t]+\\|[ \t]+\\)"
      0 'fixed-pitch prepend))))

;; does not work well with variable pitch mode
;; ;; NIX-EMACS-PACKAGE: mdview
;; (use-package mdview
;;   :after markdown-ts-mode
;;   :defer t
;;   :custom
;;   (mdview-initial-view 'view)
;;   :bind
;;   (:map markdown-ts-mode-map
;;         ("C-c C-v" . mdview-toggle)))

;; (add-to-list 'major-mode-remap-alist '(markdown-mode . markdown-ts-mode))

;; Optional global A/B toggle:
;; (define-minor-mode nagy-prose-font-mode
;;   "Use variable-pitch prose font in Markdown TS and Org buffers."
;;   :global t
;;   :lighter nil
;;   (if nagy-prose-font-mode
;;       (progn
;;         (add-hook 'markdown-ts-mode-hook #'nagy-prose-font-setup)
;;         (add-hook 'org-mode-hook #'nagy-prose-font-setup))
;;     (remove-hook 'markdown-ts-mode-hook #'nagy-prose-font-setup)
;;     (remove-hook 'org-mode-hook #'nagy-prose-font-setup))
;;   (dolist (buf (buffer-list))
;;     (with-current-buffer buf
;;       (when (derived-mode-p 'markdown-ts-mode 'org-mode)
;;         (variable-pitch-mode (if nagy-prose-font-mode 1 -1))))))
;;
;; (nagy-prose-font-mode 1)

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
;;   (org-mode . org-pretty-table-mode))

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
  ;; (dired-mode . denote-dired-mode)
  :config
  (defun nagy-disable-auto-insert-mode (orig-fun &rest args)
    (if auto-insert-mode
        (progn (auto-insert-mode -1)
               (apply orig-fun args)
               (auto-insert-mode 1))
      (apply orig-fun args)))
  (advice-add 'denote :around #'nagy-disable-auto-insert-mode)
  (with-eval-after-load 'nagy-dired ; to wait for drfl-mode
    (add-hook 'dired-mode-hook #'denote-dired-mode)))

;; NIX-EMACS-PACKAGE: org-transclusion
(use-package org-transclusion
  :defer t)

;; NIX-EMACS-PACKAGE: org-jxl-images
(use-package org-jxl-images
  :defer t
  :hook
  (org-mode . org-jxl-inline-mode))

;; NIX-EMACS-PACKAGE: org-tidy
(use-package org-tidy
  :defer t)
;; :custom
;; (org-tidy-properties-style 'invisible))

;; NIX-EMACS-PACKAGE: org-modern
(use-package org-modern
  :defer t
  :hook
  (org-mode . org-modern-mode))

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

(provide 'nagy-org)
;;; nagy-org.el ends here
