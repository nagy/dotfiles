;;; nagy-mode-line.el --- Mode line configuration -*- lexical-binding: t; -*-
;; Package-Requires: ((emacs "30.1") tired buffer-url)

(require 'buffer-url)

;;; Commentary:

;; Custom mode line.  The right block shows the file size and the buffer
;; process.  Everything after `mode-line-format-right-align' renders
;; flush with the right edge of the window.
;;
;; `mode-line-buffer-identification' cannot carry the buffer name here,
;; because Dired overrides it.  The `%b' element in `mode-line-format'
;; does that job instead.

;;; Code:

(defvar nagy-mode-line-buffer-url
  '((:eval (when-let* ((url (buffer-url-get)))
             (concat (propertize (buffer-url-pretty-print url)
                                 'face '(:inherit (show-paren-match bold)))
                     " "))))
  "Mode line constructs showing the URL of the current buffer.")

(put 'nagy-mode-line-buffer-url 'risky-local-variable t)

(defvar nagy-mode-line-position
  '((:eval (when display-line-numbers-mode
             (buffer-line-count-string))))
  "Mode line construct holding the line count of the current buffer.")

(put 'nagy-mode-line-position 'risky-local-variable t)

(defvar nagy-mode-line-right
  '(""
    nagy-mode-line-buffer-url
    ;; File Size.  `buffer-file-name' non-nil renders the cadr form.
    ((buffer-file-name "%IB "))
    ;; Process
    (:eval
     (if-let* ((proc (get-buffer-process (current-buffer))))
         (concat (propertize "⚋" 'face 'font-lock-comment-face)
                 (propertize (format "%s" (or (process-id proc) 0))
                             'face 'nagy-nuanced-green))
       (if (derived-mode-p 'exwm-mode)
           `(:propertize ,(format "#x%X" exwm--id) face shadow)
         nagy-mode-line-position))))
  "Mode line constructs rendered at the right edge of the window.")

(put 'nagy-mode-line-right 'risky-local-variable t)

(defvar-local nagy-mode-line--show-default-directory t
  "Non-nil means the mode line shows the default directory.")

(declare-function tired-shorten-path "tired-core" (path))

(defvar-local nagy-mode-line--default-directory-cache nil
  "Cons of cached `default-directory' and its shortened form.")
(put 'nagy-mode-line--default-directory-cache 'permanent-local t)

(defun nagy-mode-line--default-directory-shorten (def-dir)
  "Return DEF-DIR shortened by the tired shorthand rules."
  (if (and nagy-mode-line--default-directory-cache
           (equal (car nagy-mode-line--default-directory-cache) def-dir))
      (cdr nagy-mode-line--default-directory-cache)
    (let ((short (abbreviate-file-name
                  (tired-shorten-path (expand-file-name def-dir)))))
      (setq nagy-mode-line--default-directory-cache (cons def-dir short))
      short)))

(defvar nagy-mode-line-default-directory-format
  '(:eval (propertize (nagy-mode-line--default-directory-shorten default-directory)
                      'face `(:inherit ,(if (mode-line-window-selected-p) '(dired-directory) nil)
                                       :weight bold
                                       :height 1.2)))
  "Mode line constructs showing the shortened default directory.")

(put 'nagy-mode-line-default-directory-format 'risky-local-variable t)

(defun nagy-mode-line--default-directory-hidden-p ()
  "Return non-nil when the mode line hides `default-directory'.
The directory is hidden when the buffer derives from `special-mode'
and `default-directory' is the temporary file directory."
  (and (or (derived-mode-p 'exwm-mode) (derived-mode-p 'special-mode))
       (equal (expand-file-name default-directory)
              (expand-file-name temporary-file-directory))))

(defun nagy-mode-line-init ()
  "Install the custom `mode-line-format' and the custom modified flag."
  (interactive)
  (setq-default mode-line-format
                '("%e"
                  mode-line-modified
                  (:eval (unless (derived-mode-p 'dired-mode 'tired-mode 'gitlab-merge-request-list-mode 'gitlab-merge-request-mode)
                           '(:propertize "%b " face (:height 1.2 :inherit mode-line-buffer-id))))
                  (:eval (unless (derived-mode-p 'exwm-mode
                                                 'dired-mode
                                                 'tired-mode
                                                 'gitlab-merge-request-list-mode
                                                 'gitlab-merge-request-mode)
                           mode-line-modes)) ; already includes a space at the end
                  (:eval (when (and nagy-mode-line--show-default-directory
                                    (not (nagy-mode-line--default-directory-hidden-p)))
                           nagy-mode-line-default-directory-format))
                  mode-line-misc-info
                  mode-line-format-right-align
                  nagy-mode-line-right))
  (setq-default mode-line-modified '((buffer-file-name "%+ "))))

(nagy-mode-line-init)

(provide 'nagy-mode-line)
;;; nagy-mode-line.el ends here
