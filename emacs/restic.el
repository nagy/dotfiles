;;; restic.el --- Browse restic snapshots -*- lexical-binding: t; -*-
;; Package-Requires: ((emacs "31.1") dash dash-shell map-extras nagy-list)

;;; Commentary:

;; Browse restic snapshots from JSON files or repository backends.

;;; Code:

(require 'cl-lib)

;; NIX-EMACS-PACKAGE: dash
(require 'dash)

;; NIX-EMACS-PACKAGE: dash-shell
(require 'dash-shell)

(require 'seq)

;; NIX-EMACS-PACKAGE: map-extras
(require 'map-extras)

(defvar restic-program "restic")

(cl-defstruct restic repo cache loaded)
(cl-defstruct restic-snapshot id tree time paths)
(map-extras-define-for-struct restic-snapshot (id tree time paths))

(defun restic--snapshot-from-json (data)
  "Return a restic snapshot from JSON DATA."
  (make-restic-snapshot :id (map-elt data "id")
                        :tree (map-elt data "tree")
                        :time (map-elt data "time")
                        :paths (map-elt data "paths")))

(defun restic--parse-snapshots (data)
  "Return DATA as a list of restic snapshots."
  (seq-map #'restic--snapshot-from-json data))

(defun restic--as-data (restic)
  (--> (dollar-json restic-program
                    "--repo" (restic-repo restic)
                    "--no-lock"
                    "snapshots"
                    "--json")
       (restic--parse-snapshots it)
       (restic--sort-cache it)))

(defun restic--snapshot-time (snapshot)
  "Return SNAPSHOT's timestamp as a time value, or nil."
  (when-let* ((time (restic-snapshot-time snapshot)))
    (ignore-errors (date-to-time time))))

(defun restic--sort-cache (cache)
  "Return CACHE sorted newest first, then by descending id."
  (sort cache
        :lessp (lambda (a b)
                 (let ((time-a (restic--snapshot-time a))
                       (time-b (restic--snapshot-time b)))
                   (cond
                    ((and time-a time-b)
                     (if (time-equal-p time-a time-b)
                         (string> (or (restic-snapshot-id a) "")
                                  (or (restic-snapshot-id b) ""))
                       (time-less-p time-b time-a)))
                    (time-a t)
                    (time-b nil)
                    (t (string> (or (restic-snapshot-id a) "")
                                (or (restic-snapshot-id b) ""))))))))

(defun restic--ensure-cache (restic)
  "Load and return the snapshot cache of RESTIC."
  (unless (restic-loaded restic)
    (setf (restic-cache restic) (restic--as-data restic)
          (restic-loaded restic) t))
  (restic-cache restic))

;; * GUI

;; NIX-EMACS-PACKAGE: nagy-list
(require 'nagy-list)

(defconst restic--nagy-list--columns
  `((id 8 ,(lambda (value)
             (propertize
              (truncate-string-to-width (or value "") 8)
              'font-lock-face 'magit-hash)))
    (tree 8 ,(lambda (value)
               (propertize
                (truncate-string-to-width (or value "") 8)
                'font-lock-face 'magit-hash)))
    (time 16 :date)
    (paths nil)))

(defun nagy-restic-list-view ()
  (setq-local nagy-list--columns restic--nagy-list--columns)
  (setq-local nagy-list--data
              (make-restic :cache (restic--sort-cache
                                   (restic--parse-snapshots (json-parse-buffer)))
                           :loaded t))
  (setq-local tabulated-list-sort-key '("Time" . t))
  (nagy-list-mode))
(add-to-list 'auto-mode-alist '("\\.restic\\.json\\'" . nagy-restic-list-view))

(defun completing-read-restic ()
  "Select and return a restic backend variable as a symbol."
  (interactive)
  (let* ((predicate (lambda (sym)
                      (and (boundp sym)
                           (restic-p (symbol-value sym)))))
         (name (completing-read
                "Restic: "
                (completion-table-with-metadata
                 obarray '((category . variable)))
                predicate t))
         (symbol (intern-soft name obarray)))
    (if (and symbol (funcall predicate symbol))
        symbol
      (user-error "Not a restic backend: %s" name))))

(defun restic-view-variable (restic)
  (interactive (list (completing-read-restic)))
  (switch-to-buffer (generate-new-buffer "*new-restic*"))
  (setq-local nagy-list--columns restic--nagy-list--columns)
  (setq-local nagy-list--data (symbol-value restic))
  (setq-local tabulated-list-sort-key '("Time" . t))
  (nagy-list-mode))

(defun make-restic-backend-for-path (path)
  (let ((it (make-restic :repo path)))
    (restic--ensure-cache it)
    it))

(declare-function dired-get-marked-files "dired")
(defun dired-restic-view-backend ()
  (interactive)
  (let ((first (car (dired-get-marked-files))))
    (switch-to-buffer (generate-new-buffer "*new-restic-from-dired*"))
    (setq-local nagy-list--columns restic--nagy-list--columns)
    (setq-local nagy-list--data (make-restic-backend-for-path first))
    (nagy-list-mode)))

;; * seq.el Integration
(cl-defmethod seqp ((_object restic))
  t)
(cl-defmethod seq-length ((sequence restic))
  (length (restic--ensure-cache sequence)))
(cl-defmethod seq-elt ((sequence restic) n)
  (elt (restic--ensure-cache sequence) n))

(cl-defmethod seq-do (function (sequence restic))
  (dotimes (i (seq-length sequence))
    (funcall function (seq-elt sequence i)))
  sequence)

(provide 'restic)
;;; restic.el ends here
