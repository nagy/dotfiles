;;; nagy-magit.el --- Magit configuration -*- lexical-binding: t; -*-
;; Package-Requires: ((emacs "30.1") general)

(require 'general)
(require 'eieio)
(eval-when-compile
  (require 'magit-section)
  (defvar magit-no-confirm))
(declare-function magit-add-section-hook "magit-section")
(declare-function magit-branch-at-point "magit-git")
(declare-function magit-branch-delete "magit-branch" (branches &optional force))
(declare-function magit-commit-at-point "magit-git")
(declare-function magit-current-section "magit-section")
(declare-function magit-delete-shelved-branch "magit-log" (branch))
(declare-function magit-delete-thing "magit-mode")
(declare-function magit-log-other "magit-log" (revs &optional args files))
(declare-function magit-region-values "magit-section" (&optional condition multiple))
(declare-function magit-remote-at-point "magit-git")
(declare-function magit-remote-remove "magit-remote" (remote))
(declare-function magit-section-match-1 "magit-section" (condition section))
(declare-function magit-section-value-if "magit-section" (condition &optional section))
(declare-function magit-stash-at-point "magit-git")
(declare-function magit-stash-clear "magit-stash" (ref))
(declare-function magit-stash-drop "magit-stash" (stash))
(declare-function magit-tag-at-point "magit-git")
(declare-function magit-tag-delete "magit-tag" (tags))
(declare-function magit-worktree-delete "magit-worktree" (worktree))

;; File sections that start collapsed in commit (`magit-revision-mode') buffers.
(defvar nagy-magit-collapsed-files
  (list (rx bol ".dockerignore" eol)
        (rx bol ".gitignore" eol)
        (rx bol "Cargo.lock" eol)
        (rx bol "flake.lock" eol)
        (rx bol "go.sum" eol)
        (rx bol "AGENTS.md" eol)
        (rx bol "CLAUDE.md" eol)
        (rx bol "LICENSE" eol))
  "Regexps matching files whose section starts collapsed in commit buffers.
Each regexp matches against the file base name.")

(defun nagy-magit--collapsed-file-p (section)
  "Return non-nil if SECTION value matches `nagy-magit-collapsed-files'."
  (let ((value (oref section value)))
    (and (stringp value)
         (let ((name (file-name-nondirectory value)))
           (seq-some (lambda (regexp)
                       (string-match-p regexp name))
                     nagy-magit-collapsed-files)))))

(defun nagy-magit-section-initial-visibility (section)
  "Return initial visibility of the file SECTION.
In `magit-revision-mode' buffers hide the file sections that match
`nagy-magit-collapsed-files' and show the other ones.  Hide file
sections in every other buffer.  Magit calls this with SECTION for
each section of type `file'."
  (cond ((not (derived-mode-p 'magit-revision-mode))
         'hide)
        ((nagy-magit--collapsed-file-p section)
         'hide)
        (t
         'show)))

(use-package transient
  :defer t
  :custom
  ;; (transient-show-popup 1.0)
  (transient-show-popup nil)) ;; Show the transient buffer via `C-t'

(defun nagy-magit--thing-values (condition at-point)
  "Return selected values matching CONDITION, or the value from AT-POINT."
  (or (magit-region-values condition)
      (when-let* ((value (funcall at-point)))
        (list value))
      (user-error "Nothing to delete at point")))

(defun nagy-magit-delete-thing ()
  "Delete the thing at point, or all things in the active region.
Do not ask for confirmation.  Branches are deleted with force."
  (interactive)
  (let ((magit-no-confirm t))
    (with-suppressed-warnings ((interactive-only magit-branch-delete))
      (magit-section-case
        (branch
         (magit-branch-delete
          (nagy-magit--thing-values 'branch #'magit-branch-at-point)
          t))
        (tag
         (magit-tag-delete
          (nagy-magit--thing-values 'tag #'magit-tag-at-point)))
        (stash
         (magit-stash-drop
          (nagy-magit--thing-values 'stash #'magit-stash-at-point)))
        (stashes
         (magit-stash-clear (or (oref it value) "refs/stash")))
        (worktree
         (dolist (worktree (nagy-magit--thing-values
                            'worktree
                            (lambda () (magit-section-value-if 'worktree))))
           (magit-worktree-delete worktree)))
        (remote
         (dolist (remote (nagy-magit--thing-values
                          'remote #'magit-remote-at-point))
           (magit-remote-remove remote)))
        (shelved-branch
         (dolist (branch (nagy-magit--thing-values
                          'shelved-branch
                          (lambda () (magit-section-value-if 'shelved-branch))))
           (magit-delete-shelved-branch branch)))
        (t
         (if-let* ((branch (magit-branch-at-point)))
             (magit-branch-delete (list branch) t)
           (call-interactively
            (or (command-remapping 'magit-delete-thing)
                #'magit-delete-thing))))))))

(defun nagy-magit-log-commit-at-point ()
  "Show log for the branch, tag, or commit at point."
  (interactive)
  (let ((ref (or (magit-branch-at-point)
                 (magit-tag-at-point)
                 (magit-commit-at-point))))
    (magit-log-other (list ref) '("--graph" "-n256" "--decorate"))))

;; NIX-EMACS-PACKAGE: magit
(use-package magit
  :commands (magit-insert-worktrees)
  :custom
  (magit-pull-or-fetch t)
  (magit-no-confirm '(resurrect
                      discard
                      reverse))
  (magit-section-initial-visibility-alist '((untracked . show)
                                            (unstaged . show)
                                            ;; (unpushed . show) ;; is this the "Recent commits" section?
                                            (staged . show)
                                            (stashes . show)
                                            (file . nagy-magit-section-initial-visibility)
                                            ;; crate.el detail buffer
                                            (crate-dependents . hide)))
  :config
  ;; (remove-hook 'magit-status-sections-hook #'magit-insert-recent-commits)
  (magit-add-section-hook 'magit-status-sections-hook #'magit-insert-worktrees nil t)
  (add-to-list 'display-buffer-alist '("^magit-revision" display-buffer-same-window))
  (add-to-list 'display-buffer-alist '("^magit-stash" display-buffer-same-window))
  (add-to-list 'display-buffer-alist '("^magit-process:" display-buffer-same-window))
  (add-to-list 'display-buffer-alist '("^magit-diff:" display-buffer-same-window))
  (add-to-list 'display-buffer-alist '("^magit:" display-buffer-same-window))
  ;; Temporarily unset these two key because they interfere with ediff mode.
  (setf (alist-get 'magit-push transient-values)
        '("--force-with-lease"))
  (setf (alist-get 'magit-rebase transient-values)
        '("--autostash" "--committer-date-is-author-date"))
  ;; Commit signature colours come from `nagy-magit-signatures', which
  ;; needs no "--show-signature" argument.  Its toggle replaces the "=S"
  ;; switch in the log transient.  Checks run in the background, so a high
  ;; `magit-log-show-signatures-limit' is cheap.
  (setq magit-log-show-signatures-limit 1000)
  ;; (transient-save-values)
  :bind
  ("H-g" . magit-status)
  ("H-L" . magit-log-buffer-file)
  ("H-R" . magit-show-refs)
  (:map magit-mode-map
        ;; ("H-b" . nagy-browse-url-of-buffer)
        ;; ("C-l" . magit-log-all-branches)
        ("H-d" . nagy-magit-delete-thing)
        ("H-l" . nagy-magit-log-commit-at-point)
        ("H-L" . magit-log-all-branches)
        ("H-<" . magit-process-buffer)
        ("H-c" . magit-commit-create)
        ("M-l" . magit-toggle-buffer-lock)
        ("M-↓" . magit-fetch-all-prune))
  (:map dired-mode-map
        ;; ("C-l" . magit-log-all-branches)
        ("H-l" . magit-log-current)
        ("H-L" . magit-log-all-branches)
        ("H-<" . magit-process-buffer))
  (:map magit-diff-mode-map
        ("SPC" . nil)) ;; was `scroll-up'
  (:map magit-log-select-mode-map
        ([remap save-kill-buffer] . magit-log-select-pick)
        ([remap kill-this-buffer] . magit-log-select-quit)
        ([remap nagy-kill-this-buffer] . magit-log-select-quit)))

;; NIX-EMACS-PACKAGE: magit-section
(use-package magit-section
  :general
  (:states 'normal :keymaps 'magit-section-mode-map
           ;; "r" #'magit-section-toggle  ; already rebase in magit itself
           "Ö" #'magit-section-cycle
           "ö" #'magit-section-toggle)
  :bind
  (:map magit-section-mode-map
        ("s-<kp-1>" . magit-section-show-level-1)
        ("s-<kp-2>" . magit-section-show-level-2)
        ("s-<kp-3>" . magit-section-show-level-3)
        ("s-<kp-4>" . magit-section-show-level-4)
        ("H-a" . magit-section-cycle)
        ("C-ö" . magit-section-cycle-global)
        ;; ("H-j" . magit-section-forward)
        ;; ("H-k" . magit-section-backward)
        ("<normal-state> <key-chord> f h" . embark-dwim)
        ("<normal-state> <key-chord> f j" . embark-act)))

;; NIX-EMACS-PACKAGE: with-editor
(use-package with-editor
  :bind
  (:map with-editor-mode-map
        ([remap save-kill-buffer] . with-editor-finish)
        ([remap kill-this-buffer] . with-editor-cancel)
        ([remap nagy-kill-this-buffer] . with-editor-cancel))
  :general
  (:states 'normal :keymaps 'with-editor-mode-map
           "ö" #'with-editor-finish))

;; NIX-EMACS-PACKAGE: browse-at-remote
(defvar-local nagy-magit-browse-at-remote--fixed-url nil)
(use-package browse-at-remote
  :commands (browse-at-remote-get-url)
  :preface
  (defun nagy-magit-browse-at-remote-kill-print ()
    (interactive)
    (when-let* ((it (or nagy-magit-browse-at-remote--fixed-url
                        (ignore-errors (browse-at-remote-get-url)))))
      (message "Copied: %S" it)
      (kill-new it)
      it))
  :custom
  (browse-at-remote-add-line-number-if-no-region-selected nil)
  :config
  ;; from doom:
  (add-to-list 'browse-at-remote-remote-type-regexps
               '(:host "^gitlab\\." :type "gitlab") 'append)
  :bind
  ("C-H-s-y" . browse-at-remote)
  ("H-s-y" . nagy-magit-browse-at-remote-kill-print))

;; NIX-EMACS-PACKAGE: difftastic
(use-package difftastic
  :defer t)

;; NIX-EMACS-PACKAGE: magit-difftastic
(use-package magit-difftastic
  :defer t)

;; NIX-EMACS-PACKAGE: git-modes
(use-package gitattributes-mode
  ;; also catch files in nix store
  :mode "-gitattributes\\'")

;; NIX-EMACS-PACKAGE: git-modes
(use-package gitconfig-mode
  ;; also catch files in nix store
  :mode "-gitconfig\\'"
  :defer t)

;; NIX-EMACS-PACKAGE: gitoxide
(use-package gitoxide
  :config
  (require 'gitoxide-magit)
  (gitoxide-magit-mode 1))

;; Round commit dates to 15-minute steps.
(defun nagy-magit--rounded-date ()
  "Return the current local time rounded down to 15 minutes."
  (let* ((now (decode-time))
         (minute (* 15 (/ (decoded-time-minute now) 15))))
    (format "%04d-%02d-%02d %02d:%02d"
            (decoded-time-year now)
            (decoded-time-month now)
            (decoded-time-day now)
            (decoded-time-hour now)
            minute)))

(defun nagy-magit--round-commit-date (orig-fn &rest args)
  "Add rounded commit dates to the environment returned by ORIG-FN.
Do not override GIT_AUTHOR_DATE or GIT_COMMITTER_DATE when already set."
  (let ((environment (apply orig-fn args))
        (date (nagy-magit--rounded-date)))
    (append
     (seq-keep
      (lambda (variable)
        (let ((prefix (concat variable "=")))
          (unless (seq-some (lambda (entry)
                              (string-prefix-p prefix entry))
                            environment)
            (concat prefix date))))
      '("GIT_AUTHOR_DATE" "GIT_COMMITTER_DATE"))
     environment)))

(advice-add 'magit-process-environment
            :around #'nagy-magit--round-commit-date)

(defun nagy-magit-commit-update ()
  "Commit staged changes with the message \"Update\"."
  (interactive)
  (magit-commit-create '("-m" "Update")))

(defun nagy-magit-commit-fix ()
  "Commit staged changes with the message \"Fix\"."
  (interactive)
  (magit-commit-create '("-m" "Fix")))

(defun nagy-magit-commit-wip ()
  "Commit staged changes with the message \"WIP\"."
  (interactive)
  (magit-commit-create '("-m" "WIP")))

(defun nagy-magit-commit-init ()
  "Commit staged changes with the message \"Init\"."
  (interactive)
  (magit-commit-create '("-m" "Init")))

(defun nagy-magit-worktree-prune ()
  "Prune stale git worktrees and report the output."
  (interactive)
  (message "Worktree prune: %s"
           (shell-command-to-string "git worktree prune --verbose")))

(provide 'nagy-magit)
;;; nagy-magit.el ends here
