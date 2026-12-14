;;; dotemacs-vc.el  -*- lexical-binding: t; -*-

;; Copyright © 2024-2026  Zhengyi Fu <i@fuzy.me>

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.


(eval-when-compile (require 'dotemacs-core))

;;;; vc

;; vc-hooks

(setq! vc-follow-symlinks t
       vc-use-incoming-outgoing-prefixes t
       vc-find-revision-no-save t
       vc-deduce-backend-nonvc-modes t ;; Deduce VC backend for all buffers
       vc-allow-async-diff t)

(after-load! vc
  (vc-auto-revert-mode))

(setq! vc-svn-diff-switches '("-x" "-u -p"))

(setq! vc-dir-auto-hide-up-to-date t)

(declare-function project-root "project.el")
(declare-function vc-git-root "vc-git.el")
(declare-function vc-read-backend "vc.el")

(defun +vc/dir-here (&optional backend)
  (interactive
   (list
    (and current-prefix-arg
         (vc-read-backend "Prompt: "))))
  (vc-dir default-directory backend))

(defun +project/vc-diff ()
  (interactive)
  (let* ((project (project-current t))
         (root (project-root project))
         (vc-backend (or (and (eq (car-safe project) 'vc)
                              (cadr project))
                         (vc-responsible-backend root "no-error")
                         (vc-read-backend "Backend: ")))
         (default-directory root))
    (vc-diff nil nil (list vc-backend (list root)))))

(defcustom vc-git-use-private-ignore-file t
  "Use user private ignore file rather than  the .gitignore file."
  :group 'vc-git
  :type 'boolean)

(define-advice vc-git-find-ignore-file (:around (orig file) use-private-ignore-file)
  (if vc-git-use-private-ignore-file
      (let ((default-directory (vc-git-root file)))
        (vc-git--git-path "info/exclude"))
    (funcall orig file)))

;; The original implementation deduces the base dir from the ignore file,
;; which is incorrect if we change the ignore file to .git/info/exclude.
(define-advice vc--ignore-base-dir (:around (old-fn) git)
  (pcase (vc-responsible-backend default-directory)
    ('Git (if (string-suffix-p
               "/.gitignore"
               (vc-call-backend 'Git 'find-ignore-file default-directory))
              (funcall old-fn)
            (vc-root-dir 'Git)))
    (_ (funcall old-fn))))

;;;; magit

(defvar magit-display-buffer-function)

(defun magit-status-other-window ()
  (interactive)
  (let ((magit-display-buffer-function
         (lambda (buffer)
           (display-buffer buffer
                           '((display-buffer-reuse-mode-window
                              display-buffer-in-previous-window)
                             (inhibit-same-window . t)
                             (inhibit-switch-frame . t))))))
    (magit-status-setup-buffer)))

(after-load! project
  (when (consp project-switch-commands)
    (add-to-list 'project-switch-commands '(magit-project-status "Magit") t)))
(defvar magit-credential-cache-daemon-process)
(defun +magit--ccdp-no-query ()
  "Avoid query process status on exit."
  (when (bound-and-true-p magit-credential-cache-daemon-process)
    (set-process-query-on-exit-flag
     magit-credential-cache-daemon-process nil)))

(declare-function transient-set-default-level "transient")

(after-load! magit
  (setq! transient-default-level 5)
  (magit-wip-mode)
  (setq magit-wip-mode-lighter ""))

(setq! magit-format-file-function #'magit-format-file-nerd-icons)
(setq! magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1)

(after-load! magit-status
  (cl-pushnew "--show-signature" (get 'magit-status-mode 'magit-log-default-arguments) :test #'string=))

(after-load! magit-log
  (cl-pushnew "--show-signature" (get 'magit-log-mode 'magit-log-default-arguments) :test #'string=))

(after-load! magit-process
  (setq! magit-tramp-pipe-stty-settings 'pty)
  (add-hook 'magit-credential-hook '+magit--ccdp-no-query 10))

(declare-function magit-staged-files "ext:magit-commit.el")
(defun +git-commit--log-edit-h ()
  (when (derived-mode-p 'log-edit-mode)
    (add-hook 'with-editor-pre-cancel-hook 'log-edit-hide-buf nil t)
    (when (string-empty-p (buffer-substring-no-properties (point-min) (line-end-position 1)))
      (let ((params
             `((log-edit-listfun . ,#'magit-staged-files)
               (log-edit-diff-function . ,#'magit-diff-while-committing))))
        (dolist (crt params)
          (set-local (car crt) (cdr crt)))
        (run-hooks 'log-edit-hook)
        (save-buffer)))))

;;;; majutsu

(setq! majutsu-display-buffer-function #'majutsu-display-buffer-same-window-except-diff-v1)

(after-load! majutsu-jjdescription
  (add-hook 'majutsu-jjdescription-setup-hook 'git-commit-setup-changelog-support))

(after-load! majutsu
  (majutsu-forge-mode))

;;;; git-commit

(after-load! git-commit
  ;; (setq git-commit-major-mode #'log-edit-mode)
  ;; TODO: figure out why setopt says "Value does not match
  ;; git-commit-style-convention-checks’s type ‘(list :convert-widget
  ;; custom-hook-convert-widget)’: (non-empty-second-line
  ;; overlong-summary-line)"
  (setq! git-commit-style-convention-checks '(non-empty-second-line overlong-summary-line))
  (add-to-list 'git-commit-trailers "Change") ; Josh-compatible change id
  (add-to-list 'git-commit-trailers "Change-Id") ; gerrit-style change id
  (add-to-list 'git-commit-trailers "Change-Series")
  (add-hook 'git-commit-post-finish-hook #'log-edit-hide-buf)
  (add-hook 'git-commit-setup-hook #'+git-commit--log-edit-h 90))

(defun git-commit-change (change-id)
  (interactive (list (read-string "Change: ")))
  (git-commit--insert-trailer "Change" change-id))

(defun git-commit-change-series (change-series)
  (interactive (list (read-string "Change-Series: ")))
  (git-commit--insert-trailer "Change-Series" change-series))

;;;; Add-Log

(defvar add-log-always-start-new-record)
(defvar add-log-buffer-file-name-function)
(declare-function add-log-find-changelog-buffer "log-edit.el")
(define-advice add-change-log-entry
    (:around (fun whoami changelog-file-name &rest rest) always-start-new-record)
  "Ensure a new change log entry is always started if file is unmodified.

This advice ensures that a new change log entry is always started if the
current change log file has not been modified.  This behavior is useful
for automating the creation of change log entries, especially when
running commands in bulk or using version control systems that expect a
new entry for each change.

If the change log file is managed by version control and up-to-date, or
if no version control system is being used, this advice will set
`add-log-always-start-new-record' to t, thereby forcing the creation of
a new change log entry.

The main logic involves checking the modification status of the current
change log buffer and determining whether the change log file is under
version control.  If the file is up-to-date or not under version control,
it sets the `add-log-always-start-new-record' variable to t to ensure a
new record is started."
  (interactive (list current-prefix-arg
                     (prompt-for-change-log-name)))
  (let* ((add-log-always-start-new-record add-log-always-start-new-record)
         (buf-file-name (funcall add-log-buffer-file-name-function))
         (buffer-file (if buf-file-name (expand-file-name buf-file-name)))
         (changelog-file-name (expand-file-name (find-change-log
                                                 changelog-file-name
                                                 buffer-file)))
         (changelog-buf (add-log-find-changelog-buffer changelog-file-name)))
    (unless (buffer-modified-p changelog-buf)
      (if (vc-registered changelog-file-name)
          (when (vc-up-to-date-p changelog-file-name)
            (setq add-log-always-start-new-record t))
        (setq add-log-always-start-new-record t)))
    (apply fun whoami changelog-file-name rest)))

;;;; diff-hl

(autoload 'diff-hl-magit-post-refresh "diff-hl")
(add-hook 'tty-setup-hook #'diff-hl-margin-mode)

(add-hook 'dired-mode-hook #'diff-hl-dired-mode)

(after-load! magit-mode
  (add-hook 'magit-post-refresh-hook #'diff-hl-magit-post-refresh))

(defvar diff-hl-side)
(defvar diff-hl-margin-symbols-alist)

(after-load! diff-hl
  (diff-hl-flydiff-mode)
  (setq diff-hl-margin-symbols-alist '((insert  . "增")
                                       (delete  . "刪")
                                       (change  . "改")
                                       (unknown . "未")
                                       (ignored . "略")))

  (setopt diff-hl-update-async
          (cond ((version<= "31" emacs-version) t)
                ((fboundp 'make-thread) 'thread)
                (t nil)))
  (setq diff-hl-disable-on-remote t)
  (add-hook 'diff-hl-margin-mode-hook #'diff-hl-margin-ensure-visible))

;; `diff-hl-changes-from-buffer' fails on compressed files.
(advice-add 'diff-hl-changes-from-buffer
            :around
            (lambda (&rest args)
              (ignore-errors (apply args)))
            '((name . ignore-errors)))

(defun diff-hl-margin-auto-width ()
  "Ensure that diff-hl margin is wide enough to display all symbols.
Calculate the maximum width of all symbols in `diff-hl-margin-symbols-alist'
and set the appropriate margin width variable accordingly.
Then refresh all windows displaying the current buffer."
  (require 'map)
  (let ((width-var (intern (format "%S-margin-width" diff-hl-side))))
    (set-local width-var (apply #'max (map-values-apply #'string-width diff-hl-margin-symbols-alist))))
  (dolist (win (get-buffer-window-list))
    (set-window-buffer win (current-buffer))))

(setq! diff-hl-margin-ensure-visible-function #'diff-hl-margin-auto-width)

(after-load! (:or diff-hl vc magit)
  (global-diff-hl-mode)
  (keymap-set diff-hl-mode-map "C-c v" diff-hl-command-map))

;;;; consult-git-log-grep

(setq! consult-git-log-grep-preview t
       consult-git-log-grep-open-function #'magit-show-commit
       consult-git-log-grep-embark-exporter 'consult-git-log-grep--export-magit-log)

;;;; quilt

(defun quilt-new-patch (patch-name)
  (interactive "sNew patch name:")
  (unless (string-suffix-p "patch" patch-name)
    (setq patch-name (concat patch-name ".patch")))
  (shell-command (concat "quilt new " (shell-quote-argument patch-name))))

(defun quilt-add-visited-file ()
  (interactive)
  (if-let* ((file (buffer-file-name)))
      (let ((basename (file-name-nondirectory file)))
        (shell-command (concat "quilt add " (shell-quote-argument basename))))
    (user-error "Buffer not visiting a file")))

(defun quilt-list-files ()
  (interactive)
  (shell-command "quilt files"))

(defun quilt-refresh ()
  (interactive)
  (shell-command "quilt refresh"))

(defun quilt-pop (arg)
  (interactive "p")
  (while (> arg 0)
    (shell-command "quilt pop")
    (cl-decf arg)))

(defun quilt-push (arg)
  (interactive "p")
  (while (> arg 0)
    (shell-command "quilt push")
    (cl-decf arg)))

(defun quilt-list-applied-patches ()
  (interactive)
  (shell-command "quilt applied"))


(provide 'dotemacs-vc)
;;; dotemacs-vc.el ends here
