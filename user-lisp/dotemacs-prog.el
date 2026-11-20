;;; dotemacs-prog.el  -*- lexical-binding: t; -*-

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


(eval-when-compile (require 'dotemacs-core)
                   (require 'cond-let))

;;;; xref

(defvar +xref--max-definitions-in-buffer 5)
(defvar xref-buffer-name)

(defun +xref-window-quit ()
  (when (buffer-live-p (get-buffer xref-buffer-name))
    (quit-windows-on xref-buffer-name)))

(declare-function xref-show-definitions-buffer-at-bottom "xref.el")

(defun +xref--show-definition (fetcher alist)
  "Use `xref-show-definitions-buffer' if the candidates are few.
Otherwise use `consult-xref'.

See `xref-show-xrefs' for FETCHER and ALIST."
  (+xref-window-quit)
  (cond-let*
    [[xrefs (funcall fetcher)]]        ; retrieve candidate xrefs list
    ((length< xrefs +xref--max-definitions-in-buffer)
     ;; few results: use a small dedicated buffer
     (xref-show-definitions-buffer-at-bottom fetcher alist))
    (t                           ; many results: let consult show them
     (consult-xref fetcher alist))))

(after-load! xref
  (setq xref-search-program
        (cond ((executable-find "rg") 'ripgrep)
              ((executable-find "ugrep") 'ugrep)
              (t 'grep))
        xref-show-definitions-function #'+xref--show-definition
        xref-auto-jump-to-first-definition t)
  (setq xref-after-jump-hook
        (cl-nsubstitute #'reposition-window #'recenter xref-after-jump-hook))

  (global-xref-mouse-mode)
  (define-keymap :keymap xref-mouse-mode-map
    "<remap> <xref-find-definitions-at-mouse>" #'embark-dwim
    "C-M-<down-mouse-1>" #'ignore
    "C-M-<mouse-1>" #'xref-find-references-at-mouse))


;;;; display-fill-column-indicator-mode

(add-hook 'prog-mode-hook #'display-fill-column-indicator-mode)


;;;; cc-mode

(setq! c-tab-always-indent nil
       c-insert-tab-function #'completion-at-point)
(defun +cc-mode--hook ()
  (add-hook 'flymake-diagnostic-functions #'flymake-clang-tidy nil t))
(add-hook 'c-mode-common-hook '+cc-mode--hook)

(alist-setq! auto-mode-alist
  "\\.[cti]pp\\'" #'c++-mode)

;;;; rust-mode

(declare-function project-prefixed-buffer-name "project.el" (arg1))

(define-advice rust--compile (:around (&rest app) project-prefix-buffer-name)
  (let ((compilation-buffer-name-function #'project-prefixed-buffer-name))
    (apply app)))


;;;; sh-script

(add-hook 'after-save-hook #'executable-make-buffer-file-executable-if-script-p)
(defun +sh-mode-h ()
  (add-hook 'flymake-diagnostic-functions #'flymake-checkbashisms nil t))
(after-load! 'sh-script
  (add-hook 'sh-mode-hook #'+sh-mode-h))
(add-hook 'sh-mode-hook #'flymake-mode)

(defun +shellcheck-auto-fix ()
  "Run shellcheck on current buffer to generate fix suggestions.
Displays suggested fixes as a diff in a temporary buffer. Prompts
user to apply the changes interactively. Requires shellcheck
executable in PATH. Applies selected changes immediately when
confirmed."
  (interactive)
  (with-output-to-temp-buffer " *shellcheck diff*"
    (call-process-region nil nil "shellcheck" nil standard-output t "-f" "diff" "-"))
  (let ((name (or (and buffer-file-name
                       (file-name-nondirectory
                        (buffer-file-name)))
                  (buffer-name))))
    (with-current-buffer " *shellcheck diff*"
      (let ((inhibit-read-only t)
            (buffer-read-only nil))
        (replace-regexp-in-region "^\\(+++ b\\|--- a\\)/-"
                                  (concat "\\1/"
                                          (replace-quote name)))
        (diff-mode)
        (font-lock-ensure))))
  (when (or noninteractive (yes-or-no-p "Apply the patch? "))
    (with-current-buffer " *shellcheck diff*"
      (diff-apply-buffer)))
  (quit-windows-on " *shellcheck diff*" t))

;;;; verilog

(defun +verilog-mode-setup ()
  (add-hook 'flymake-diagnostic-functions #'flymake-verilator nil t))

(add-hook 'verilog-mode-hook #'+verilog-mode-setup)

;;;; javascript

(declare-function js-jsx--comment-region "js.el")

(defun js-jsx-enable-comments ()
  "Enable JSX comments."
  (setq-local comment-region-function #'js-jsx--comment-region))

(defun js-jsx-enable-sgml ()
  "Enable sgml commands in JSX buffers."
  (eval-and-compile (require 'sgml-mode))
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map (current-local-map))
    (use-local-map map)
    (define-key map (kbd "C-c C-b") #'sgml-skip-tag-backward)
    (define-key map (kbd "C-c C-d") #'sgml-delete-tag)
    (define-key map (kbd "C-c C-e") #'sgml-close-tag)
    (define-key map (kbd "C-c C-f") #'sgml-skip-tag-forward)
    (define-key map (kbd "C-c C-o") #'sgml-tag)
    (define-key map (kbd "C-c C-t") #'sgml-tag)))

(add-hook 'js-jsx-after-enable-hook #'js-jsx-enable-comments)
(add-hook 'js-jsx-after-enable-hook #'js-jsx-enable-sgml)

;;;; markdown

(after-load! markdown-mode
  (keymap-set markdown-mode-map      "C-x C-q" #'markdown-view-mode)
  (keymap-set markdown-view-mode-map "C-x C-q" #'markdown-mode)
  (keymap-set gfm-mode-map           "C-x C-q" #'gfm-view-mode)
  (keymap-set gfm-view-mode-map      "C-x C-q" #'gfm-mode)
  (add-hook 'markdown-mode-hook #'visual-line-mode))

;;;; pcap-mode

(alist-setq! auto-mode-alist
  "\\.pcapng\\'" #'pcap-mode)

(add-hook 'pcap-mode-hook #'hl-line-mode)

;;;; udev rules

;; Use prog-mode to edit udev rules.

(defun udev-rules-mode ()
  "Turn on `prog-mode' mode and set up for udev rules."
  (interactive)
  (prog-mode)
  (let ((st (syntax-table)))
    (modify-syntax-entry ?# "<" st)
    (modify-syntax-entry ?\n ">" st)))

(alist-setq! auto-mode-alist
  "\\.rules\\'" #'udev-rules-mode)

;;;; project

;; (setq project-list-file (locate-user-emacs-file '("projects.eld.zst")))

(declare-function project-root "project.el" (&rest rest))
(defun +project--external-roots ()
  (and-let* ((project (project-current))
             (root (project-root project))
             (project-root-file (expand-file-name ".emacs-project" root))
             ((file-exists-p project-root-file)))
    (with-temp-buffer
      (insert-file-contents project-root-file)
      (goto-char (point-min))
      (let ((default-directory root)
            (metadata (read (current-buffer))))
        (append (alist-get 'external-roots metadata)
                (list (vc-root-dir)))))))

(defun create-emacs-project-file (dir)
  (interactive (list (read-directory-name "Project root: " default-directory nil t)))
  (let ((default-directory dir))
    (if (file-exists-p ".emacs-project")
        (user-error "Project exists")
      (with-temp-buffer
        (insert ";; Emacs project marker   -*- mode: lisp-data; -*-\n\n"
                "()"
                "\n")
        (write-region nil nil ".emacs-project")))
    (project--clear-cache)))

(after-load! project
  (setq project-switch-commands 'project-prefix-or-any-command)
  (setq-default project-vc-external-roots-function #'+project--external-roots)
  (setq project-compilation-buffer-name-function #'project-prefixed-buffer-name)
  (setq project-vc-ignores (seq-union project-vc-ignores '(".pc")))
  (setq project-vc-extra-root-markers
        (seq-union project-vc-extra-root-markers
                   '(".emacs-project" "configure.ac" "Cargo.toml" "package.json")))

  (project-compile-history-mode))

(defvar dotemacs-prog--project-files-ignore-vcs nil)

(cl-defmethod project-files :around (_project &optional _dirs)
  (let ((dotemacs-prog--project-files-ignore-vcs t))
    (cl-call-next-method)))

(defvar project-files-relative-names)
;; Use fd to speed up C-u C-x p f.
(define-advice project--files-in-directory (:around (orig-fn dir ignores &optional files) fd)
  (require 'find-dired)
  (require 'xref)
  (let* ((dir (file-name-as-directory dir))
         (default-directory dir)
         (fd-exe (or (executable-find "fd" t)
                     (executable-find "fdfind" t)))
         ;; Make sure ~/ etc. in local directory name is
         ;; expanded and not left for the shell command
         ;; to interpret.
         (localdir (file-name-unquote (file-local-name (expand-file-name dir))))
         (command (format "%s --color never --no-follow %s %s --type file --print0 %s ."
                          fd-exe
                          (if dotemacs-prog--project-files-ignore-vcs
                              "--ignore-vcs"
                            "--no-ignore-vcs")
                          (mapconcat (lambda (pat) (shell-quote-argument (concat "--exclude=" pat))) ignores " ")
                          (if files
                              (shell-quote-argument (string-join files "|"))
                            "''")))
         res)
    (if (not fd-exe)
        (funcall orig-fn dir ignores files)
      (with-temp-buffer
        (let* ((gc-cons-threshold most-positive-fixnum)
               (status
                (process-file-shell-command command nil t))
               (pt (point-min)))
          (unless (zerop status)
            (goto-char (point-min))
            (if (and
                 (not (eql status 127))
                 (search-forward "Permission denied\n" nil t))
                (let ((end (1- (point))))
                  (re-search-backward "\\`\\|\0")
                  (error "File listing failed: %s"
                         (buffer-substring (1+ (point)) end)))
              (error "File listing failed: %s" (buffer-string))))
          (goto-char pt)
          (while (search-forward "\0" nil t)
            (push (buffer-substring-no-properties (+ pt 2) (1- (point)))
                  res)
            (setq pt (point)))))
      (if project-files-relative-names
          (sort res #'string<)
        (project--remote-file-names
         (mapcar (lambda (s) (concat localdir s))
                 (sort res #'string<)))))))


;;;; compile

(setq! compilation-always-kill t
       compilation-ask-about-save t
       compilation-scroll-output 'first-error)

(after-load! compile
  (setq compilation-error-regexp-alist
        (seq-filter (lambda (lang)
                      (memq lang
                            '(bash
                              python-tracebacks-and-caml
                              cmake
                              cmake-info
                              clang-include
                              gcc-include
                              rust-panic
                              lua
                              lua-stack
                              gmake
                              gnu
                              perl
                              rust
                              shellcheck
                              guile-file
                              guile-line
                              typescript-tsc-plain
                              typescript-tsc-pretty
                              nix)))
                    compilation-error-regexp-alist)))

;;;; ansi-osc and color

(add-hook 'compilation-filter-hook #'ansi-color-compilation-filter)
(add-hook 'compilation-filter-hook #'ansi-osc-compilation-filter)

(setq! ansi-osc-for-compilation-buffer t
       ansi-color-for-compilation-mode t
       ansi-color-for-comint-mode t)

;;;; comint

(add-hook 'comint-output-filter-functions #'comint-osc-process-output)
(setq! comint-prompt-read-only t
       comint-input-ring-size 10000
       comint-input-ignoredups t
       comint-history-isearch 'dwim
       comint-input-autoexpand t
       comint-insert-previous-argument-from-end t
       comint-buffer-maximum-size 20000
       comint-scroll-to-bottom-on-input t
       comint-move-point-for-output nil
       comint-scroll-show-maximum-output nil
       comint-pager "cat")

;;;; grep

(setq! grep-use-headings t)

(defun ugrep (command-args)
  "Run ugrep with COMMAND-ARGS.
Interactively, prompt for a ugrep command with a default prefix."
  (interactive
   (list (read-shell-command "Run ugrep: "
                             "ugrep --color=auto -nH --null "
                             'grep-history)))
  (grep command-args))

(defun ripgrep (command-args)
  "Run ripgrep with COMMAND-ARGS.
Interactively, prompt for a ripgrep command with a default prefix."
  (interactive
   (list (read-shell-command "Run ripgrep: "
                             "rg --color=auto -nH --null "
                             'grep-history)))
  (grep command-args))

;;;; Diff

(after-load! diff-mode
  ;; Unbind M-o (diff-goto-source) because we bind M-o globally to
  ;; other-window.  diff-goto-source is also available on C-c C-c.
  (keymap-unset diff-mode-map "M-o"))

;;;; Ediff

(defvar ediff-saved-window-configuration nil
  "Window configuration saved before Ediff starts.
Used by `ediff-restore-window-config-mode'.")

(defun ediff-restore-window-config-before-setup ()
  "Save the current window configuration before Ediff setup.
Intended for use in `ediff-before-setup-hook'."
  (setq ediff-saved-window-configuration (current-window-configuration)))

(defun ediff-restore-window-config-startup ()
  "Install hooks to restore the saved window configuration.
 Intended for use in `ediff-startup-hook'."
  (let* ((win-conf ediff-saved-window-configuration)
         (restore-fn (lambda () (run-at-time 0 nil #'set-window-configuration win-conf))))
    (setq ediff-saved-window-configuration nil) ; Prevent retaining reference
    (add-hook 'ediff-quit-hook restore-fn nil t)
    (add-hook 'ediff-suspend-hook restore-fn nil t)))

(define-minor-mode ediff-restore-window-config-mode
  "Toggle automatic window configuration restoration for Ediff.
 When enabled, the window configuration before Ediff is saved and
 restored after Ediff quits or suspends."
  :global t
  :group 'ediff
  (if ediff-restore-window-config-mode
      (progn
        (add-hook 'ediff-before-setup-hook
                  #'ediff-restore-window-config-before-setup)
        (add-hook 'ediff-startup-hook
                  #'ediff-restore-window-config-startup))
    (remove-hook 'ediff-before-setup-hook
                 #'ediff-restore-window-config-before-setup)
    (remove-hook 'ediff-startup-hook
                 #'ediff-restore-window-config-startup)
    (setq ediff-saved-window-configuration nil)))

(after-load! ediff-wind
  (ediff-enable-chinese-help)
  (ediff-restore-window-config-mode)
  (setq ediff-window-setup-function #'ediff-setup-windows-plain)
  (setq ediff-split-window-function #'split-window-sensibly))

(provide 'dotemacs-prog)
;;; dotemacs-prog.el ends here
