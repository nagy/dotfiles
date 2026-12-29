;;; nagy-exwm.el --- config emacs packages -*- lexical-binding: t; -*-
;; Package-Requires: ((emacs "30.1") evil-escape nagy-emacs nagy-url nagy-gc)

;; NIX-EMACS-PACKAGE: modus-themes
(require 'modus-themes)

;; NIX-EMACS-PACKAGE: dash
(require 'dash)
;; NIX-EMACS-PACKAGE: evil
(require 'evil)
(eval-when-compile
  (require 'dired))

;; NIX-EMACS-PACKAGE: nagy-dired
(require 'nagy-dired)

;; NIX-EMACS-PACKAGE: dash-shell
(require 'dash-shell)

(require 'key-chord)

(declare-function ibuffer-filter-by-used-mode "ibuf-ext")

(defun my-screenshot ()
  (interactive)
  (start-process-shell-command
   "screenshot"
   (get-buffer-create " *screenshot*")
   "scrot --select - | xclip -verbose -selection clipboard -t image/png"))

(keymap-global-set "s-<f5>" #'my-screenshot)

;; NIX-EMACS-PACKAGE: nix-mode
(require 'nix)

(defun my-screenshot-store ()
  (interactive)
  (let* ((dir (make-temp-file "screenshot-" t))
         (png (expand-file-name "screenshot.png" dir)))
    (unwind-protect
        (progn
          (unless (zerop (call-process "maim" nil nil nil "--select" png))
            (user-error "Screenshot cancelled"))
          (let ((store (nix--process-string "store" "add-file" png)))
            (kill-new store)
            (message "Copied: %s" store)))
      (delete-directory dir t))))

(keymap-global-set "S-s-<f5>" #'my-screenshot-store)

(defun nagy-mute-microphone ()
  (interactive)
  (dollar-string "pactl" "set-source-mute" "@DEFAULT_SOURCE@" "toggle"))
(keymap-global-set "s-?" #'nagy-mute-microphone)

(defun nagy-playerctl-play-pause ()
  (interactive)
  (dollar-string "playerctl" "play-pause"))
(keymap-global-set "s-ß" #'nagy-playerctl-play-pause)

;; TODO prevent rollover
(defun nagy-move-tab-right (arg)
  (interactive "P")
  (tab-bar-move-tab (or arg 1)))
(keymap-global-set "S-s-<delete>" #'nagy-move-tab-right)
(defun nagy-move-tab-left (arg)
  (interactive "P")
  (tab-bar-move-tab (* -1 (or arg 1))))
(keymap-global-set "s-<backspace>" #'nagy-move-tab-left)

(defun update-current-frame-fontset ()
  (interactive)
  ;; (set-fontset-font t 'unicode (font-spec :family "Noto Sans Symbols") nil 'append)
  (set-fontset-font t 'unicode (font-spec :family "Noto Sans Symbols2") nil 'append)
  (set-fontset-font t 'unicode (font-spec :family "Noto Sans Math") nil 'append)
  (set-fontset-font t 'unicode (font-spec :family "Noto Sans Gothic") nil 'append)
  (set-fontset-font t 'unicode (font-spec :family "NotoMusic") nil 'append)
  (set-fontset-font t 'unicode (font-spec :family "Iosevka Comfy") nil 'prepend)
  (set-fontset-font t ?⨎ (font-spec :family "DejaVu Sans") nil 'prepend)
  (set-fontset-font t ?⨏ (font-spec :family "DejaVu Sans") nil 'prepend)
  (set-fontset-font t ?⌯ (font-spec :family "Unifont"))
  (set-fontset-font t 'emoji (font-spec :family "Noto Emoji"))
  (set-fontset-font t ?⚶ (font-spec :family "DejaVu Sans"))
  (set-fontset-font t ?☂ (font-spec :family "Noto Emoji"))
  (set-fontset-font t ?⌬ (font-spec :family "DejaVu Sans"))
  (set-fontset-font t ?⦵ (font-spec :family "FreeSerif"))
  (set-fontset-font t ?☇ (font-spec :family "DejaVu Sans"))
  (set-fontset-font t ?⌥ (font-spec :family "DejaVu Sans"))
  (set-fontset-font t ?🗑 (font-spec :family "Noto Emoji"))
  ;; (set-fontset-font t ?⎇ (font-spec :family "Noto Emoji"))
  ;; (set-fontset-font t ?🔰 (font-spec :family "Noto Emoji"))
  ;; (set-fontset-font t ?❖ (font-spec :family "Noto Emoji"))
  ;; 🔷
  (set-fontset-font t ?⩎ (font-spec :family "Unifont"))
  (set-fontset-font t ?⩏ (font-spec :family "Unifont"))
  ;; These are "symbols"
  (set-fontset-font t ?🎛 (font-spec :family "Noto Emoji"))
  (set-fontset-font t ?❄ (font-spec :family "Noto Emoji"))
  (set-fontset-font t ?⛓ (font-spec :family "Noto Emoji"))
  (set-fontset-font t ?〒 (font-spec :family "Noto Emoji"))
  (set-fontset-font t ?☁ (font-spec :family "Noto Emoji"))
  ;; (set-fontset-font t ?〜 (font-spec :family "Noto Emoji"))
  ;; force iosevka comfy
  (dolist (it '(?※ ?┋ ?○ ?⟻ ?✦ ?∨ ?≢ ?↡ ?⇣ ?⊢ ?⍳ ?⋮ ?⁝ ?♁ ?∴ ?⌿ ?◉
                   ?∅ ?∧ ?↻ ?⒈ ?⒉ ?⇘ ?⟼ ?☐ ?⋯ ?◇ ?□ ?∃ ?⍺ ?⬖ ?⬗
                   ?♪ ?⚇ ?∀ ?⌀ ?∄ ?✄ ?☉ ?∡ ?☿ ?ⓐ ?● ?♄ ?↞ ?↠ ?☆ ?◫
                   ?┄ ?♯ ?↧ ?⅞ ?⊻ ?⊽ ?⅜ ?⅛ ?∿ ?π ?〉 ?〈
                   ?┃ ?⍜ ?⋋ ?⋌ ?⏚ ?⎎ ?▱ ?◺ ?◸ ?▰ ?◿ ?◹
                   ?☈ ?↯ ?⇊ ?⇉ ?⇇ ?⇈ ?‼ ?↜ ?↝ ?⋱ ?⚆ ?∵ ?⏢ ?▫ ?⍼
                   ?⚀ ?⚁ ?⚂ ?⚃ ?⚄ ?⚅ ?⎵ ?⋔ ?⎍ ?⌂ ?δ))
    (set-fontset-font t it (font-spec :family "Iosevka Comfy")))
  (dolist (it '(?▮ ?⧻))
    (set-fontset-font t it (font-spec :family "IosevkaTerm Nerd Font"))))

(defvar brightness--value 0)

;; make (setf)-able
;; maybe: https://github.com/mschuldt/backlight.el ?
(defun brightness-up ()
  (interactive)
  (let ((default-directory temporary-file-directory))
    (incf brightness--value 5)
    (setq brightness--value (min 100 brightness--value))
    (dolist (backlight-driver-name (directory-files "/sys/class/backlight/" nil (rx (any "a-z"))))
      (call-process "brightnessctl" nil nil nil
                    (format "--device=%s" backlight-driver-name) "set" (format "%d%%" brightness--value)))
    (message "Brightness set to %d" brightness--value)))
(keymap-global-set "<XF86MonBrightnessUp>" #'brightness-up)

(defun brightness-down ()
  (interactive)
  (let ((default-directory temporary-file-directory))
    (decf brightness--value 5)
    (setq brightness--value (max 0 brightness--value))
    (dolist (backlight-driver-name (directory-files "/sys/class/backlight/" nil (rx (any "a-z"))))
      (call-process "brightnessctl" nil nil nil
                    (format "--device=%s" backlight-driver-name) "set" (format "%d%%" brightness--value)))
    (message "Brightness set to %d" brightness--value)))
(keymap-global-set "<XF86MonBrightnessDown>" #'brightness-down)

(defvar exwm-class-name)
(declare-function exwm-input-set-local-simulation-keys "exwm-input")
(declare-function exwm-input--update-global-prefix-keys "exwm-input")

;; NIX-EMACS-PACKAGE: exwm
(use-package exwm
  :if (eq window-system 'x)
  :commands (exwm-randr-refresh exwm-workspace-rename-buffer)
  :preface
  (defun tab-last ()
    (interactive)
    (tab-bar-switch-to-last-tab))
  (defun tab-first ()
    (interactive)
    (tab-bar-select-tab 1))
  (defun ibuffer-exwm ()
    (interactive)
    (if (get-buffer "*Ibuffer*")
        (progn
          (switch-to-buffer "*Ibuffer*")
          (revert-buffer))
      (ibuffer)
      (ibuffer-filter-by-used-mode 'exwm-mode)))
  (defun nagy-fix-frame ()
    "Frames directly started in exwm have some missing keys like s-💤.
aka xcompose is not properly initialized in the first frame."
    (interactive)
    ;; we have to use this because if we use `exwm-workspace-number'
    ;; then the first frame does not work with xcompose keys like s-💤
    (make-frame)
    (global-hl-line-mode -1)
    (call-interactively #'modus-themes-toggle)
    (call-interactively #'modus-themes-toggle)
    (global-hl-line-mode -1)
    (when (fboundp 'evil-escape-mode)
      (evil-escape-mode -1))
    (exwm-randr-refresh)
    (evil-mode)
    (GC-DISABLE)
    (setq-default lexical-binding t)
    (update-current-frame-fontset))
  (defun nagy-exwm-rename-buffer ()
    (exwm-workspace-rename-buffer
     (--> (concat (pcase exwm-class-name
                    ("Alacritty" "")
                    ("firefox" "")
                    ("Zathura" "📓")
                    ("Nsxiv" "⌧")
                    ("ChartRenderer" "📈")
                    (_))
                  (or exwm-title "*EXWM*"))
          (string-remove-suffix " — Mozilla Firefox" it)
          (string-remove-suffix " — Mozilla Firefox Private Browsing" it)
          (string-remove-suffix " - YouTube" it)
          (string-remove-suffix " – Chart Renderer" it))))
  (defun nagy-update-exwm-input-global-keys ()
    (interactive)
    ;; we have to use the internal variable instead of
    ;; `exwm-input-global-keys' do that we do not have to set the
    ;; command that it bounds to again ( even though we use it to
    ;; condition the insertion of the key into the list itself).
    (setq exwm-input--global-keys nil)
    (map-keymap
     (lambda (key _binding)
       (let* ((key-desc (single-key-description key))
              (case-fold-search nil))

         ;; (when (string-prefix-p "s-" key-desc))
         (when (string-match-p
                (rx bos
                    (or (seq "s-" (any "a-z"))
                        (seq "s-" (any "A-Z"))
                        (seq "s-" (any "0-9"))
                        "s-ß"
                        "s-?"
                        "s-<XF86Paste>"
                        "s-<prior>"
                        "s-<next>"
                        "s-<home>"
                        "s-<end>"
                        "s-SPC" ;; find-file-home
                        "s-<return>" ;; eshell
                        "s-<escape>" ;; exwm-reset
                        "s-<f1>"
                        "s-<f5>" ;; my-screenshot
                        "S-s-<f5>" ;; my-screenshot-store
                        "s-<f12>"
                        "s-="
                        "s-<home>"
                        "s-<end>"
                        "<XF86Explorer>"
                        "C-<XF86Explorer>"
                        "<XF86AudioMute>"
                        "<XF86AudioLowerVolume>"
                        "<XF86AudioRaiseVolume>"
                        "<XF86MonBrightnessDown>"
                        "<XF86MonBrightnessUp>"
                        "s-<XF86Tools>"
                        "s-⨏" ;; bookmark
                        "s-ſ" ;; bookmark
                        "s-þ" ;; bookmark
                        "s-»" ;; browse-url-from-kill
                        "H-<f2>" ;; `nagy-cycle-themes'
                        "s-D"
                        "s-·" ;; `dired-jump-proc'
                        "H-L" ;; `nagy-emacs-exwm-magit-log-all-branches'
                        "s-j") ;; `nagy-exwm-alternative-buffer'

                    eos)
                key-desc)
           (let* ((key-vector (kbd key-desc))
                  (key-command (key-binding key-vector)))
             (when key-command
               ;; (message "exwm: %s:%s" key-vector key-desc)
               (cl-pushnew key-vector exwm-input--global-keys))))))

     (current-global-map))
    (exwm-input--update-global-prefix-keys))
  (defun nagy-randr--build-monitor-plist ()
    "Build `exwm-randr-workspace-monitor-plist' from current monitors."
    (setopt exwm-randr-workspace-monitor-plist
            (let ((i 0))
              (flatten-list
               (mapcar (lambda (monitor)
                         (prog1 (list i (alist-get 'name monitor))
                           (incf i)))
                       (display-monitor-attributes-list))))))
  :demand t
  :custom
  (exwm-manage-force-tiling t)
  (exwm-replace nil) ;; never ask to replace window manager
  ;; (exwm-workspace-number 1)
  (exwm-workspace-show-all-buffers t)
  (exwm-layout-show-all-buffers t)
  (exwm-manage-configurations '((t char-mode t)))
  ;; After (placeholder — computed dynamically):
  ;; (exwm-randr-workspace-monitor-plist nil)
  ;; https://github.com/ch11ng/exwm/issues/889
  ;; Frame focus bug
  (mouse-autoselect-window t)
  (focus-follows-mouse t)
  ;; :hook
  ;; (exwm-manage-finish . (lambda () (cd temporary-file-directory)))
  :config
  ;; Add these hooks in a suitable place (e.g., as done in exwm-config-default)
  (add-hook 'exwm-update-class-hook #'nagy-exwm-rename-buffer)
  (add-hook 'exwm-update-title-hook #'nagy-exwm-rename-buffer)
  (add-hook 'exwm-manage-finish-hook (lambda () (cd temporary-file-directory)))
  ;; (add-hook 'exwm-manage-finish-hook (lambda () (setq-local nagy-mode-line--show-default-directory nil)))
  (add-hook 'exwm-init-hook #'nagy-fix-frame)
  (evil-set-initial-state 'exwm-mode 'emacs)
  (exwm-randr-mode 1)
  ;; starting with exwm-202602xx+ ( or after commit
  ;; 3b861e2d030b1bf87e745decfca9b5f4f36179e0 or starting with 0.35 )
  ;; we cannot immediately execute this. it needs to be delayed until
  ;; an unknown other event has happend.
  ;; (run-at-time 30 nil #'exwm-wm-mode)
  ;; (exwm-wm-mode 1)
  ;; Run once at startup
  (nagy-randr--build-monitor-plist)
  ;; Re-run whenever monitors change (dock/undock, plug/unplug)
  (add-hook 'exwm-randr-screen-change-hook #'nagy-randr--build-monitor-plist)
  :bind
  ("s-I" . ibuffer-exwm)
  ("s-<escape>" . exwm-reset)
  ("s-<next>" . tab-next)
  ("s-<home>" . tab-first))

(defun delete-window-or-tab (&optional WINDOW)
  (interactive)
  (if (= 1 (length (window-list)))
      (tab-close)
    (delete-window WINDOW)
    (balance-windows)))
(keymap-global-set "s-d" #'delete-window-or-tab)

;; (keymap-global-set "s-o" #'next-window-any-frame)
;; (keymap-global-set "s-H" #'evil-window-move-far-left)
;; (keymap-global-set "s-L" #'evil-window-move-far-right)
;; (keymap-global-set "s-J" #'evil-window-move-very-bottom)
;; (keymap-global-set "s-K" #'evil-window-move-very-top)

(defun start-terminal (&rest args)
  (declare (indent 0))
  (unless (display-graphic-p)
    (user-error "No display for terminal."))
  (apply #'start-process
         "terminal" nil "alacritty"
         "--option" (format "font.size=%d" (/ (face-attribute 'default :height) 9))
         (cl-remove-if-not #'identity args)))

(defun htop ()
  (interactive)
  (start-terminal "--title" "htop" "-e" "htop"))

(declare-function dayp "nagy-modus-themes")
(defun dool ()
  (interactive)
  (if (dayp)
      (start-terminal "--title" "dool" "-e" "dool" "--bytes" "-N" "wlp4s0" "--bw")
    (start-terminal "--title" "dool" "-e" "dool" "--bytes" "-N" "wlp4s0")))

(defvar terminal-number 1)

(defun terminal ()
  (interactive)
  (start-terminal "--title" (number-to-string (incf terminal-number))))

(keymap-global-set "s-+" #'terminal)
;; (evil-global-set-key 'normal "." #'terminal)
(evil-global-set-key 'normal "," #'terminal)
(declare-function ghostel "ghostel")
(with-eval-after-load 'dired
  (evil-define-key 'normal dired-mode-map "." #'ghostel))
(with-eval-after-load 'magit
  (evil-define-key 'normal magit-status-mode-map "." #'ghostel))

(defun nsxiv ()
  (interactive)
  (with-environment-variables
      (("XDG_CACHE_HOME" (concat temporary-file-directory "/xdg-cache")))
    (make-process :name "nsxiv"
                  :buffer nil
                  :connection-type 'pipe
                  :noquery t
                  :command '("nsxiv"
                             "--scale-mode" "f"
                             "--thumbnail"
                             "--no-bar"
                             ;; "--private"
                             "."))))

(keymap-global-set "<pause>" #'nsxiv)

(require 'browse-url)
(defun firefox ()
  (interactive)
  (start-process "firefox" nil browse-url-firefox-program "--new-window"))
(keymap-global-set "<XF86Explorer>" #'firefox)

(defun firefox-private-window ()
  (interactive)
  (start-process "firefox" nil browse-url-firefox-program "--private-window"))
(keymap-global-set "C-<XF86Explorer>" #'firefox-private-window)

(defun font-size-toggle ()
  (interactive)
  (when-let* ((it (face-attribute 'default :height)))
    (set-face-attribute 'default nil
                        :height (if (>= it 139) 100 140))))
;; (setopt split-window-preferred-function #'split-window-horizontally)

(keymap-global-set "H-<f1>" #'font-size-toggle)
(keymap-set evil-normal-state-map "<key-chord> - r" #'font-size-toggle)
(key-chord-register-keys ?- ?r)

(defun font-size-smol ()
  (interactive)
  (when-let* ((it (face-attribute 'default :height)))
    (set-face-attribute 'default nil
                        :height (if (>= it 100) 90 100))))
(keymap-global-set "H-<f12>" #'font-size-smol)

(defun buffer-from-clipboard ()
  (interactive)
  (switch-to-buffer (generate-new-buffer "*clipboard*"))
  (text-mode) ;; To get rid of `fundamental-mode'
  (insert (or (gui-selection-value)
              (car kill-ring)))
  (goto-char (point-min))
  ;; extras
  (save-excursion
    (cond
     ((string-prefix-p "https://" (buffer-string))
      (goto-char (point-max))
      (insert "\nThis is a URL\n"))
     ((string-prefix-p "(defun" (buffer-string))
      (emacs-lisp-mode))
     ((ignore-errors (json-parse-buffer))
      (json-ts-mode)))))

(keymap-global-set "s-7" #'buffer-from-clipboard)

;;; URL dispatch -------------------------------------------------------------

;; NIX-EMACS-PACKAGE: bruvtab
(use-package bruvtab
  :defer t)

(defgroup nagy-exwm-url nil
  "Showing alternative Emacs buffers for URLs displayed in EXWM windows."
  :group 'applications)

(defcustom nagy-exwm-url-handlers
  '(("\\`https://crates\\.io/crates/" . browse-url)
    ("\\`https://github\\.com/nagy/" . browse-url))
  "Alist of URL regexps and functions displaying alternative information.
When a split command or `nagy-exwm-alternative-buffer' (remapped from
`dired-jump') is invoked on an EXWM browser window, the URL of its active
tab is looked up with `nagy-exwm-url-for-buffer' and the first entry whose
REGEXP matches the URL has its FUNCTION called with one argument, the URL.
Other packages can add their own entries with `add-to-list'."
  :type '(repeat (cons (regexp :tag "URL regexp")
                       (function :tag "Handler function"))))

(defcustom nagy-exwm-url-magit-handlers
  '(("\\`https://github\\.com/nagy/" . nagy-exwm-url-magit-log-all))
  "Like `nagy-exwm-url-handlers', but used by `nagy-exwm-magit-log-all-branches'
(the `magit-log-buffer-file' remapping in `exwm-mode-map')."
  :type '(repeat (cons (regexp :tag "URL regexp")
                       (function :tag "Handler function"))))

(defun nagy-exwm-url-for-buffer (&optional buffer)
  "Return the URL of the active browser tab shown by this EXWM buffer, or nil.
Delegates to `bruvtab-url-for-buffer' when the `bruvtab' package is loaded."
  (and (with-current-buffer (or buffer (current-buffer))
         (derived-mode-p 'exwm-mode))
       (fboundp 'bruvtab-url-for-buffer)
       (bruvtab-url-for-buffer (or buffer (current-buffer)))))

(defun nagy-exwm-url-dispatch (url &optional handlers)
  "Call the handler of the first entry in HANDLERS matching URL.
HANDLERS defaults to `nagy-exwm-url-handlers'.  Return the handler's
result, or nil when no entry matches."
  (when-let* ((entry (seq-find (lambda (entry)
                                 (string-match-p (car entry) url))
                               (or handlers nagy-exwm-url-handlers))))
    (funcall (cdr entry) url)))

(defun nagy-exwm-alternative-buffer ()
  "Display an Emacs buffer with alternative information for this URL.
URL is the one currently shown by this EXWM browser window, dispatched
through `nagy-exwm-url-handlers'."
  (interactive)
  (when-let* ((url (nagy-exwm-url-for-buffer)))
    (nagy-exwm-url-dispatch url)))

(declare-function magit-log-all-branches "magit-log")
(defun nagy-exwm-url-magit-log-all (url)
  "Run `magit-log-all-branches' on the local clone of github.com/nagy URL."
  (with-directory
      (concat "/data/github.com/nagy/"
              (string-remove-prefix "https://github.com/nagy/" url)
              ".git")
    (magit-log-all-branches)))

(defun nagy-exwm-magit-log-all-branches ()
  (interactive)
  (when-let* ((url (nagy-exwm-url-for-buffer)))
    (nagy-exwm-url-dispatch url nagy-exwm-url-magit-handlers)))

(with-eval-after-load 'exwm
  (define-key exwm-mode-map [remap dired-jump] #'nagy-exwm-alternative-buffer)
  (define-key exwm-mode-map [remap magit-log-buffer-file]
              #'nagy-exwm-magit-log-all-branches))

(provide 'nagy-exwm)
;;; nagy-exwm.el ends here
