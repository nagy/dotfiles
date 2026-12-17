;;; nagy-modus-themes.el --- Modus themes configuration -*- lexical-binding: t; -*-
;; Package-Requires: ((emacs "30.1"))

;; NIX-EMACS-PACKAGE: modus-themes
(require 'modus-themes)

(defun dayp ()
  "Return non-nil if it is day (aka light theme)."
  (eq (frame-parameter nil 'background-mode) 'light))

(defvar nagy--in-theme-cycle nil
  "Non-nil while `nagy-cycle-themes' switches themes.")

;; Backwards compatibility for modus-themes 5 to modus-themes 4 code

;; Background-tinted faces — for use as :inherit targets
(defface nagy-nuanced-green  '((t)) "Subtle green background face."  :group 'emacs)
(defface nagy-nuanced-red    '((t)) "Subtle red background face."    :group 'emacs)
(defface nagy-nuanced-cyan   '((t)) "Subtle cyan background face."   :group 'emacs)
(defface nagy-intense-blue   '((t)) "Intense blue background face."  :group 'emacs)
(defface nagy-intense-cyan   '((t)) "Intense cyan background face."  :group 'emacs)
(defface nagy-intense-green  '((t)) "Intense green background face." :group 'emacs)
(defface nagy-intense-red    '((t)) "Intense red background face."   :group 'emacs)
(defface nagy-intense-magenta '((t)) "Intense magenta background face." :group 'emacs)
(defface nagy-intense-yellow '((t)) "Intense yellow background face." :group 'emacs)
(defface nagy-subtle-blue    '((t)) "Subtle blue background face."    :group 'emacs)
(defface nagy-subtle-cyan    '((t)) "Subtle cyan background face."    :group 'emacs)
(defface nagy-subtle-red     '((t)) "Subtle red background face."     :group 'emacs)
(defface nagy-subtle-yellow  '((t)) "Subtle yellow background face."  :group 'emacs)
(defface nagy-subtle-green   '((t)) "Subtle green background face."   :group 'emacs)

;; Foreground-only faces
(defface nagy-fg-red-intense    '((t)) "Intense red foreground face."    :group 'emacs)
(defface nagy-fg-red-faint      '((t)) "Faint red foreground face."      :group 'emacs)
(defface nagy-fg-yellow-intense '((t)) "Intense yellow foreground face." :group 'emacs)
(defface nagy-fg-yellow-faint   '((t)) "Faint yellow foreground face."   :group 'emacs)
(defface nagy-fg-green-intense  '((t)) "Intense green foreground face."  :group 'emacs)
(defface nagy-fg-green-faint    '((t)) "Faint green foreground face."    :group 'emacs)

(use-package modus-themes
  :demand t
  :preface
  (defun nagy-modus-themes--set-environment ()
    "Set environment variables for the active Modus theme."
    (interactive)
    (setenv "GTK_THEME" (if (dayp) "" "Adwaita:dark")))

  (defun ala-fix-theme ()
    "Reload the alacritty theme.
Do nothing when the switcher is absent or fails.  This runs from
`modus-themes-after-load-theme-hook', which `exwm-init-hook' triggers,
so a hard error aborts EXWM start-up."
    (interactive)
    (unless nagy--in-theme-cycle
      (when-let* ((cmd (if (dayp) "ala-day" "ala-night"))
                  ((executable-find cmd)))
        (unless (zerop (call-process cmd))
          (message "ala-fix-theme: %s failed" cmd)))))
  (defun nagy-cycle-themes ()
    "Cycle through modus-operandi, modus-vivendi and naysayer."
    (interactive)
    (let* ((themes '(modus-operandi modus-vivendi naysayer))
           (current (seq-find (lambda (theme)
                                (memq theme custom-enabled-themes))
                              themes))
           (next (or (cadr (memq current themes))
                     (car themes)))
           (cmd (format "ala-%s" next))
           (nagy--in-theme-cycle t))
      (mapc #'disable-theme (copy-sequence custom-enabled-themes))
      (if (eq next 'naysayer)
          (load-theme next :no-confirm)
        (modus-themes-load-theme next))
      (if (executable-find cmd)
          (unless (zerop (call-process cmd))
            (message "nagy-cycle-themes: %s failed" cmd))
        (message "nagy-cycle-themes: %s not found" cmd))))
  (defun nagy-modus-themes--register-custom-faces ()
    (interactive)
    (modus-themes-with-colors
      (custom-theme-set-faces
       (modus-themes-get-current-theme)
       ;; `(default ((,c :height 100)))
       `(org-block ((,c :background unspecified)))
       `(org-block-begin-line ((,c :background unspecified)))
       `(org-block-end-line ((,c :background unspecified)))
       `(treesit-fold-replacement-face ((,c :box unspecified)))
       `(treesit-fold-replacement-mouse-face ((,c :box unspecified)))
       `(parinfer-rust-dim-parens ((,c :foreground unspecified :inherit (parenthesis))))
       `(window-divider ((((class color) (min-colors 256) (background light))
                          :foreground "black")
                         (((class color) (min-colors 256) (background dark))
                          :foreground "gray20")))
       `(dired-header ((,c :height unspecified :foundry unspecified)))
       `(magit-section-heading ((,c :inherit modus-themes-heading-3)))
       `(fixed-pitch ((,c :height unspecified)))
       `(header-line ((,c :background unspecified)))
       `(eros-result-overlay-face ((,c :background unspecified :box (:line-width -1 :color ,fg-main))))
       `(flymake-error ((,c :underline unspecified :inherit nagy-intense-red)))
       `(flymake-warning ((,c :underline unspecified :inherit nagy-intense-yellow)))
       `(flymake-note ((,c :underline unspecified :inherit nagy-intense-green)))
       `(line-number ((,c :foreground unspecified :background unspecified :inherit (parenthesis default))))
       `(line-number-current-line ((,c :foreground unspecified :background unspecified :inherit line-number)))
       `(nix-search-version ((,c :inherit marginalia-version)))
       `(nix-search-description ((,c :inherit marginalia-documentation)))
       `(nameless-face ((,c :inherit font-lock-comment-delimiter-face)))
       `(jinx-misspelled ((,c :inherit nagy-subtle-yellow)))
       `(eglot-highlight-symbol-face ((,c :underline t :bold t)))
       `(eglot-diagnostic-tag-unnecessary-face ((,c :underline unspecified :inherit nagy-intense-green)))
       `(scroll-bar ((((class color) (min-colors 256) (background light))
                      :background ,bg-main :foreground "#ccc")
                     (((class color) (min-colors 256) (background dark))
                      :background ,bg-main :foreground "#333"))) ; fg here so custom-set-faces does not reset it
       `(margin ((,c :background ,bg-main)))
       ;; High contrast
       `(mode-line ((,c :box (:line-width 2))))
       `(mode-line-inactive ((,c :foreground ,fg-main :box (:line-width 2 :color ,bg-main) :background ,bg-main)))
       ;; (set-face-attribute 'tab-bar-tab nil :inherit 'unspecified) ;; remove 'bold
       `(tab-bar-tab          ((,c :box (:line-width 2 :color ,fg-main))))
       `(tab-bar-tab-inactive ((,c :box (:line-width 2 :color ,bg-main) :background ,bg-main))) ;; use same-color box to fix "jumping"
       `(tab-bar ((,c :box nil :background ,bg-main)))
       `(tab-line ((,c :box nil :background ,bg-main))))))

  (defun nagy-modus-themes--register-derived-faces ()
    "Register colors on `nagy-*' faces in the active Modus theme."
    (when-let* ((theme (modus-themes-get-current-theme)))
      (let ((bg-faces '((nagy-nuanced-green  . bg-green-nuanced)
                        (nagy-nuanced-red    . bg-red-nuanced)
                        (nagy-nuanced-cyan   . bg-cyan-nuanced)
                        (nagy-intense-blue   . bg-blue-intense)
                        (nagy-intense-cyan   . bg-cyan-intense)
                        (nagy-intense-green  . bg-green-intense)
                        (nagy-intense-red    . bg-red-intense)
                        (nagy-intense-magenta . bg-magenta-intense)
                        (nagy-intense-yellow . bg-yellow-intense)
                        (nagy-subtle-blue    . bg-blue-subtle)
                        (nagy-subtle-cyan    . bg-cyan-subtle)
                        (nagy-subtle-red     . bg-red-subtle)
                        (nagy-subtle-yellow  . bg-yellow-subtle)
                        (nagy-subtle-green   . bg-green-subtle)))
            (fg-faces '((nagy-fg-red-intense    . red-intense)
                        (nagy-fg-red-faint      . red-faint)
                        (nagy-fg-yellow-intense . yellow-intense)
                        (nagy-fg-yellow-faint   . yellow-faint)
                        (nagy-fg-green-intense  . green-intense)
                        (nagy-fg-green-faint    . green-faint)))
            (specs nil))
        ;; Background-tinted faces
        (pcase-dolist (`(,face . ,bg-color) bg-faces)
          (push `(,face ((t :foreground ,(modus-themes-get-color-value 'fg-main)
                            :background ,(modus-themes-get-color-value bg-color))))
                specs))
        ;; Foreground-only faces
        (pcase-dolist (`(,face . ,fg-color) fg-faces)
          (push `(,face ((t :foreground ,(modus-themes-get-color-value fg-color)
                            :background ,(modus-themes-get-color-value 'bg-main))))
                specs))
        (apply #'custom-theme-set-faces theme (nreverse specs)))))

  (defun nagy-modus-themes--on-theme-disable (theme)
    "Restore environment after a Modus theme is disabled."
    (when (and (plist-get (get theme 'theme-properties) :modus-core-palette)
               (not (modus-themes-get-current-theme)))
      (setenv "GTK_THEME" (if (dayp) "" "Adwaita:dark"))
      (ala-fix-theme)))
  :bind
  ("H-<f2>" . nagy-cycle-themes)
  :custom
  (modus-themes-bold-constructs t)
  (modus-themes-slanted-constructs t)   ; kursiv
  ;; (modus-themes-org-blocks 'tinted-background)
  (modus-themes-mixed-fonts t)
  (modus-themes-variable-pitch-ui nil)
  (modus-themes-completions '((matches . (background))
                              (selection . (semibold accented intense))
                              (popup . (accented))))
  (modus-themes-common-palette-overrides '((bg-mode-line-active bg-main)
                                           (bg-mode-line-inactive bg-inactive)
                                           (bg-region bg-blue-subtle)
                                           ;; (bg-tab-bar bg-main)
                                           ;; (bg-tab-current bg-active)
                                           ;; (bg-tab-other bg-inactive)
                                           (fg-region unspecified)))

  :hook
  (modus-themes-after-load-theme-hook . nagy-modus-themes--set-environment)
  (modus-themes-after-load-theme-hook . ala-fix-theme)
  (modus-themes-after-load-theme-hook . nagy-modus-themes--register-custom-faces)
  (modus-themes-after-load-theme-hook . nagy-modus-themes--register-derived-faces)
  :config
  ;; (add-hook 'modus-themes-after-load-theme-hook #'nagy-modus-themes--set-environment)
  ;; (add-hook 'modus-themes-after-load-theme-hook #'ala-fix-theme)
  ;; (add-hook 'modus-themes-after-load-theme-hook #'nagy-modus-themes--register-derived-faces)
  (when (boundp 'disable-theme-functions)
    (add-hook 'disable-theme-functions #'nagy-modus-themes--on-theme-disable)))

(modus-themes-load-theme 'modus-vivendi)

;; NIX-EMACS-PACKAGE: paren-face
(use-package paren-face
  :demand t
  :custom
  ;; (paren-face-modes '(...))
  (paren-face-regexp "[][(){};,]")
  :preface
  (defun nagy--fix-paren-face ()
    (interactive)
    (when-let* ((theme (modus-themes-get-current-theme)))
      (custom-theme-set-faces
       theme
       `(parenthesis ((((background light)) :foreground "#ccc")
                      (((background dark)) :foreground "#333"))))))
  :config
  (global-paren-face-mode 1)
  (nagy--fix-paren-face)
  (add-to-list 'paren-face-modes 'js-mode)
  (add-to-list 'paren-face-modes 'typescript-mode)
  (add-to-list 'paren-face-modes 'js-json-mode)
  (add-to-list 'paren-face-modes 'c-mode)
  (add-to-list 'paren-face-modes 'c++-mode)
  (add-to-list 'paren-face-modes 'nix-mode)
  (add-to-list 'paren-face-modes 'rustic-mode)
  (add-to-list 'paren-face-modes 'hy-mode)
  (add-to-list 'paren-face-modes 'nickel-mode)
  (add-to-list 'paren-face-modes 'python-mode)
  (add-to-list 'paren-face-modes 'python-ts-mode)
  (add-to-list 'paren-face-modes 'rust-ts-mode)
  (add-to-list 'paren-face-modes 'conf-toml-mode)
  (add-to-list 'paren-face-modes 'sql-mode)
  (add-to-list 'paren-face-modes 'zig-mode)
  (add-to-list 'paren-face-modes 'java-mode)
  (add-to-list 'paren-face-modes 'yaml-mode)
  (add-to-list 'paren-face-modes 'hcl-mode)
  (add-to-list 'paren-face-modes 'go-mode)
  (add-to-list 'paren-face-modes 'go-dot-mod-mode)
  (add-to-list 'paren-face-modes 'lua-mode)
  (add-to-list 'paren-face-modes 'fennel-mode)
  ;; (add-hook 'modus-themes-after-load-theme-hook #'nagy--fix-paren-face 100) ;; needs to be at the end
  :hook
  (modus-themes-after-load-theme-hook . nagy--fix-paren-face))


;; NIX-EMACS-PACKAGE: nerd-icons
(use-package nerd-icons
  :demand t
  :bind
  ("C-H-s-e" . nerd-icons-insert))

(provide 'nagy-modus-themes)
;;; nagy-modus-themes.el ends here
