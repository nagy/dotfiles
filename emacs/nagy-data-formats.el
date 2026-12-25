;;; nagy-data-formats.el --- Data format modes -*- lexical-binding: t; -*-
;; Package-Requires: ((emacs "30.1") reformatter nagy-use-package)

(require 'general)
(require 'treesit)

;; * Tree-sitter

(setopt treesit-font-lock-level
        '((nix-ts-mode . 4)
          (go-ts-mode . 4)
          (go-mod-ts-mode . 4)
          (go-work-ts-mode . 4)))

(defun nagy-treesit--diagnostic-region (beg end)
  "Return a non-empty region to highlight a tree-sitter syntax error.
BEG and END delimit the error node; zero-width missing nodes are
widened to an adjacent visible character."
  (if (< beg end)
      (cons beg (min end (+ beg 200)))
    (save-excursion
      (goto-char beg)
      (skip-chars-forward " \t\n")
      (if (< (point) (point-max))
          (cons (point) (1+ (point)))
        (goto-char (point-max))
        (skip-chars-backward " \t\n")
        (cons (max (point-min) (1- (point))) (point))))))

(defun nagy-treesit--flymake (report-fn &rest _args)
  "Flymake backend reporting tree-sitter syntax errors."
  (let (diags)
    (save-restriction
      (widen)
      (when-let* ((root (and treesit-primary-parser
                              (treesit-parser-root-node treesit-primary-parser)))
                  ((treesit-node-check root 'has-error)))
        (dolist (cap (treesit-query-capture
                      root "[(ERROR) @error (MISSING) @missing]"))
          (let* ((node (cdr cap))
                 (missing (treesit-node-check node 'missing)))
            (when (or missing (treesit-node-check node 'has-error))
              (let* ((region (nagy-treesit--diagnostic-region
                              (treesit-node-start node)
                              (treesit-node-end node)))
                     (text (string-trim
                            (replace-regexp-in-string
                             "[ \t\n\r]+" " " (treesit-node-text node t))))
                     (msg (if missing
                              (format "Missing %s" (treesit-node-type node))
                            (format "Syntax error%s"
                                    (if (string-empty-p text)
                                        ""
                                      (format ": %.40s" text))))))
                (push (flymake-make-diagnostic
                       (current-buffer) (car region) (cdr region)
                       :error msg)
                      diags)))))))
    (funcall report-fn (nreverse diags))))

(put 'nagy-treesit--flymake 'flymake-always-safe t)

(defun nagy-treesit-flymake-setup ()
  "Enable Flymake with the tree-sitter diagnostics backend."
  (require 'flymake)
  (add-hook 'flymake-diagnostic-functions #'nagy-treesit--flymake nil t)
  (flymake-mode 1))

;; * JSON

(add-to-list 'major-mode-remap-alist '(js-json-mode . json-ts-mode))
(add-hook 'json-ts-mode-hook #'nagy-treesit-flymake-setup)

;; NIX-EMACS-PACKAGE: jq-mode
(use-package jq-mode
  :preface
  (reformatter-define jqfmt
    :group 'emacs
    :program "jqfmt"
    :args '("-ob" "-ar" "-op" "pipe"))
  :defer t
  ;; :mode "\\.jq\\'"
  ;; :interpreter "jq"
  ;; :hook
  ;; (jq-mode . jqfmt-on-save-mode)
  :bind
  (:map jq-mode-map
        ("C-⊢" . jqfmt-buffer))
  :general
  (:states 'normal :keymaps 'jq-mode-map
           "⊢" #'jqfmt-buffer))

;; * YAML

(use-package yaml-ts-mode
  :defer t
  :preface
  (reformatter-define yq-format
    :group 'js
    :program "yq"
    :args `("--prettyPrint" ,(or (buffer-file-name) input-file)))
  :hook
  (yaml-ts-mode . yq-format-on-save-mode)
  :bind
  ("H-M-y" . yaml-ts-mode))

(add-to-list 'major-mode-remap-alist '(yaml-mode . yaml-ts-mode))

;; * TOML

(use-package toml-ts-mode
  :defer t)
;; :config
;; (add-to-list 'paren-face-modes 'toml-ts-mode)
;; (defvar my/toml-ts-bracket-rules
;;   (treesit-font-lock-rules
;;    :language 'toml
;;    :feature 'bracket
;;    :override t
;;    '((["[" "]" "{" "}"]) @nagy-subtle-yellow)))
;; (add-hook 'toml-ts-mode-hook
;;           (lambda ()
;;             (setq-local treesit-font-lock-settings
;;                         (append treesit-font-lock-settings my/toml-ts-bracket-rules))))

(add-to-list 'major-mode-remap-alist '(conf-toml-mode . toml-ts-mode))

;; NIX-EMACS-PACKAGE: toml-ts-cargo-mode
(use-package toml-ts-cargo-mode
  :defer t
  ;; :custom
  ;; (toml-ts-cargo-mode-...)
  :hook
  (toml-ts-mode . toml-ts-cargo-mode))

;; * CSV

;; NIX-EMACS-PACKAGE: csv-mode
(use-package csv-mode
  :defer t
  ;; :custom
  ;; (csv-align-style 'centre)
  ;; :config
  ;; (csv-align-mode)
  :bind
  ("H-M-c" . csv-mode))

;; NIX-EMACS-PACKAGE: pandoc
(use-package pandoc
  :preface
  (defun nagy-text-to-plain ()
    (interactive)
    (pcase-exhaustive major-mode
      ('mhtml-mode
       (let ((buffer (generate-new-buffer (concat "Pandoc Plain: " (buffer-name)))))
         (call-process-region nil nil "pandoc" nil buffer nil
                              "--to=plain"
                              "--wrap=none"
                              "--from=html")
         (switch-to-buffer buffer)
         (goto-char (point-min))
         (text-mode)))))
  ;; (olivetti-mode)
  ;; (let ((inhibit-message t))
  ;;   (olivetti-set-width 80))

  ;; (evil-global-set-key 'motion (kbd "g H-M-t") #'nagy-text-to-plain)
  (defun nagy-text-to-org ()
    (interactive)
    (pcase-exhaustive major-mode
      ('mhtml-mode
       (let ((buffer (generate-new-buffer (concat "Pandoc Org: " (buffer-name)))))
         (call-process-region nil nil "pandoc" nil buffer nil
                              "--to=org"
                              "--wrap=none"
                              "--from=html")
         (switch-to-buffer buffer)
         (goto-char (point-min))
         (org-mode))))))

;; (evil-global-set-key 'motion (kbd "g H-M-o") #'nagy-text-to-org)

;; NIX-EMACS-PACKAGE: units-mode
(use-package units-mode
  :defer t)

(provide 'nagy-data-formats)
;;; nagy-data-formats.el ends here
