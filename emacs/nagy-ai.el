;;; nagy-ai.el --- AI configuration -*- lexical-binding: t; -*-
;; Package-Requires: ((emacs "30.1") evil nagy-emacs)

(require 'dired)
(require 'evil)

;; New name: Pilish https://github.com/dnouri/pilish/releases/tag/v3.0.0
;; Readme section how to upgrade : https://github.com/dnouri/pilish#upgrading-from-pi-coding-agent-%EF%B8%8F
;; NIX-EMACS-PACKAGE: pilish
(use-package pilish
  :defer t
  :preface
  (defun nagy-ai--pilish-switch-to-input ()
    (interactive)
    (switch-to-buffer pilish--input-buffer))
  (defun nagy-ai--pilish-switch-to-chat ()
    (interactive)
    (switch-to-buffer pilish--chat-buffer))
  :custom
  (pilish-quit-without-confirmation t)
  (pilish-thinking-display 'hidden)
  (pilish-essential-grammar-action 'warn)
  (pilish-executable '("agent" "pi"))
  ;; (pilish-copy-raw-markdown t)
  ;; (pilish-bash-preview-lines 5)
  ;; (pilish-tool-preview-lines 10)
  :bind
  ("C-ð" . pilish)
  ;; (:map dired-mode-map
  ;;       ("C-ð" . pilish))
  (:map pilish-chat-mode-map
        ;; ([remap save-kill-buffer] . pilish-send)
        ([remap kill-this-buffer] . pilish-quit)
        ([remap nagy-kill-this-buffer] . pilish-quit)
        ([remap evil-append] . magit-status)
        ("s-a" . nagy-ai--pilish-switch-to-input)
        ("H-a" . nagy-ai--pilish-switch-to-input))
  (:map pilish-input-mode-map
        ([remap save-kill-buffer] . pilish-send)
        ([remap save-buffer] . pilish-send)
        ([remap kill-this-buffer] . pilish-quit)
        ([remap nagy-kill-this-buffer] . pilish-quit)
        ("s-a" . nagy-ai--pilish-switch-to-chat)
        ("H-a" . nagy-ai--pilish-switch-to-chat)))

(declare-function comint-send-input "comint")
;; NIX-EMACS-PACKAGE: agent-shell
(use-package agent-shell
  :custom
  ;; (agent-shell-prefer-viewport-interaction t))
  (agent-shell-show-config-icons nil)
  (agent-shell-show-welcome-message nil)
  (agent-shell-header-style 'text) ;; or nil for no header
  (agent-shell-text-file-capabilities nil)
  (agent-shell-session-strategy 'new)
  (agent-shell-agent-configs '(agent-shell-pi-make-agent-config))
  (agent-shell-preferred-agent-config 'pi)
  (agent-shell-confirm-interrupt nil)
  (agent-shell-pi-acp-command '("agent" "pi-acp"))
  ;; (agent-shell-file-completion-enabled nil)
  (agent-shell-transcript-file-path-function nil) ;; pi already saves under ~/.pi/agent/sessions/
  ;; (agent-shell-shot-cost-indicator t)  ;; future release
  :defer t
  :config
  ;; Evil state-specific RET behavior: insert mode = newline, normal mode = send
  (evil-define-key 'insert agent-shell-mode-map (kbd "RET") #'newline)
  (evil-define-key 'normal agent-shell-mode-map (kbd "RET") #'comint-send-input)
  ;; Configure *agent-shell-diff* buffers to start in Emacs state
  (add-hook 'diff-mode-hook
            (lambda ()
              (when (string-match-p "\\*agent-shell-diff\\*" (buffer-name))
                (evil-emacs-state))))
  :hook
  (agent-shell-mode . yublin-mode)
  :bind
  ("C-Ð" . agent-shell)
  (:map agent-shell-mode-map
        ("s-a" . agent-shell-other-buffer)
        ("H-a" . agent-shell-other-buffer)
        ([remap revert-buffer-quick] . agent-shell-clear-buffer))
  (:map agent-shell-viewport-edit-mode-map
        ("s-a" . agent-shell-other-buffer)
        ("H-a" . agent-shell-other-buffer)
        ([remap kill-this-buffer] . agent-shell-viewport-compose-cancel)
        ([remap nagy-kill-this-buffer] . agent-shell-viewport-compose-cancel)))

;; NIX-EMACS-PACKAGE: agent-shell-links
(use-package agent-shell-links
  :defer t)

;; NIX-EMACS-PACKAGE: request
(require 'request)

(defun nagy-ai-deepseek-balance ()
  "Fetch DeepSeek account total balance via GET /user/balance.
Return the total balance value, or nil on error."
  (let* ((api-key (or (getenv "DEEPSEEK_API_KEY")
                      (error "Environment variable DEEPSEEK_API_KEY is not set")))
         (response
          (request-response-data
           (request "https://api.deepseek.com/user/balance"
             :headers `(("Authorization" . ,(concat "Bearer " api-key)))
             :parser #'json-parse-buffer
             :sync t
             :error (lambda (&rest args)
                      (message "DeepSeek balance request failed: %S" args))))))
    (when-let* ((infos (and response (gethash "balance_infos" response))))
      (unless (seq-empty-p infos)
        ;; Inline: balance result = total_balance of first balance_info entry.
        (gethash "total_balance" (elt infos 0))))))

(declare-function project-current "project")
(declare-function project-root "project")
(declare-function nixos-nixpkgs-path "nixos" ())
(require 'vc-git)
(defvar terminal-number) ;; from nagy-exwm.el
(defun start-ai-agent (arg)
  (declare (indent 0))
  (interactive "P")
  (unless (display-graphic-p)
    (user-error "No display for terminal."))
  (let* ((dir (expand-file-name (or (vc-git-root default-directory) default-directory)))
         (proj (project-current nil dir))
         (workdir (expand-file-name (if proj (project-root proj) dir)))
         (raw-name (and arg (read-string "Pi session name: ")))
         (name (and raw-name (not (string= raw-name "")) raw-name))
         (title (format "%s – %d – Pi%s"
                        (abbreviate-file-name workdir)
                        (incf terminal-number)
                        (if name (concat ": " name) "")))
         (flake-p (with-directory workdir (file-exists-p "flake.nix")))
         (prefix (if flake-p
                     `("agent" "nix" "shell" "." "-c"
                       "nix" "develop"
                       "--override-input" "nixpkgs"
                       ,(or (progn (require 'nixos) (nixos-nixpkgs-path))
                            (user-error "Cannot resolve <nixpkgs>"))
                       "-c")
                   '("agent")))
         (command-args (append prefix '("pi-bun-aot") (and name (list "--name" name)))))
    (with-directory workdir
      (apply #'start-process "terminal" nil "alacritty"
             "--option" (format "font.size=%d" (/ (face-attribute 'default :height) 9))
             "--title" title
             "--command" command-args))))
(evil-global-set-key 'normal (kbd "C-,") #'start-ai-agent)

;; ;;;autoload
;; (defun amdgpu-top ()
;;   (interactive)
;;   (start-terminal "--title" "amdgpu-top" "-e" "R:" "amdgpu_top"))

;; NIX-EMACS-PACKAGE: mcp
(use-package mcp
  :defer t)

;; NIX-EMACS-PACKAGE: pictl
(use-package pictl
  :defer t)

(provide 'nagy-ai)
;;; nagy-ai.el ends here
