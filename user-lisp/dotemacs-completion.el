;;; dotemacs-completion.el  -*- lexical-binding: t; -*-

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

;;;; orderless

(eval-when-compile (require 'dotemacs-core))
(eval-when-compile (require 'orderless))

(orderless-define-completion-style orderless+flex
  (orderless-matching-styles '(orderless-flex)))

(orderless-define-completion-style orderless+prefixes
  (orderless-matching-styles '(orderless-prefixes
                               orderless-literal
                               orderless-regexp)))

(orderless-define-completion-style orderless+initialism
  (orderless-matching-styles '(orderless-initialism
                               orderless-literal
                               orderless-regexp)))

(setq completion-styles '(orderless basic))

(setq completion-category-defaults nil)

(setq completion-category-overrides
      '(
        (file        . ((styles . (partial-completion))))

        (symbol-help . ((styles . (orderless+initialism))))

        (eglot       . ((styles . (orderless))))
        (eglot-capf  . ((styles . (orderless))))

        (project-file . ((styles . (orderless+prefixes))
                         (display-sort-function . identity)
                         (cycle-sort-function . identity)))

        (ffap-menu . ((display-sort-function . identity)
                      (cycle-sort-function . identity)))

        (embark-keybinding . ((styles . (orderless+prefixes))))))

(setq completion-pcm-leading-wildcard t)

(setq read-file-name-completion-ignore-case t)
(setq read-buffer-completion-ignore-case t)
(setq completion-ignore-case t)

;; Registers an orderless dispatcher that makes
;; 1) the “$” suffix work together with Consult’s tofu suffixes, and
;; 2) dotted file-extension patterns of the form “.EXT”.

(defun +orderless--consult-suffix ()
  (if (and (boundp 'consult--tofu-char) (boundp 'consult--tofu-range))
      (format "[%c-%c]*$" consult--tofu-char
              (+ consult--tofu-char consult--tofu-range -1))
    "$"))

(defun +orderless--consult-dispatch (word _index _total)
  (cond
   ((string-suffix-p "$" word)
    `(orderless-regexp . ,(concat (substring word 0 -1) (+orderless--consult-suffix))))
   ((and (or minibuffer-completing-file-name
             (and-let* ((cat (orderless--metadata-get 'category)))
               (or (memq cat '(file project-file recentf))
                   (memq 'file (get cat 'completion-category-parents))))
             (derived-mode-p 'eshell-mode))
         (string-match-p "\\`\\.." word))
    `(orderless-regexp . ,(concat "\\." (substring word 1) (+orderless--consult-suffix))))))

(after-load! orderless
  (add-to-list 'orderless-style-dispatchers #'+orderless--consult-dispatch))

;;;; Default completion UI

(setq completions-format 'one-column
      completions-detailed t
      completions-group t
      completions-sort 'historical
      completions-max-height 15
      minibuffer-visible-completions 'up-down
      completion-eager-update t
      completion-eager-display t
      completion-auto-help 'always
      completion-show-help nil
      completion-show-inline-help nil)

(keymap-unset minibuffer-local-completion-map "SPC")

;;;; vertico

;; Allow recursive minibuffers, so commands invoked from within the minibuffer
;; (e.g., C-x C-f followed by M-:) can themselves use the minibuffer.
(setq! enable-recursive-minibuffers t)
(minibuffer-depth-indicate-mode)
(setq! minibuffer-depth-indicator-function
       (lambda (depth)
         (propertize
          (concat (make-string depth ?⮐) " ")
          'face 'minibuffer-depth-indicator)))

;; Autoload Vertico's main advice function and apply it around the two core
;; completing-read entry points, ensuring Vertico is used everywhere Emacs
;; prompts for completions.
(autoload 'vertico--advice "vertico")
(advice-add #'completing-read-default :around #'vertico--advice)
(advice-add #'completing-read-multiple :around #'vertico--advice)

(after-load! vertico
  (require 'orderless)
  (setq vertico-quick1 "htnsd"
        vertico-quick2 "ueoai")
  (add-hook 'minibuffer-setup-hook #'vertico-repeat-save)
  (vertico-mode)
  (vertico-multiform-mode)
  (define-keymap :keymap vertico-map
    ;; vertico-repeat
    "M-P"   #'vertico-repeat-previous
    "M-N"   #'vertico-repeat-next
    ;; vertico-quick
    "C-q"   #'vertico-quick-insert
    "M-q"   #'vertico-quick-exit))

(setq! vertico-multiform-commands
       '((switch-to-buffer unobtrusive)
         ;; for `dired-goto-file' and `ibuffer-jump-to-buffer' we already
         ;; have an annotated table of all the entries, so we only need
         ;; minimal display like `flat' or `unobtrusive'.
         (dired-goto-file flat)
         (ibuffer-jump-to-buffer flat)
         (meow-visit flat)))

(setq! vertico-multiform-categories
       '(;; use ido-like directory navigation for `file'.
         (file (:keymap . vertico-directory-map))
         ;; use `grid' to show more candidates
         (embark-keybinding grid)
         (jinx grid (vertico-grid-annotate . 20) (vertico-count . 4))
         (gpg-key)
         (recentf unobtrusive)
         (consult-history)
         (nil grid)))

;;;; marginalia

(autoload 'marginalia--minibuffer-setup "marginalia")
(add-hook 'minibuffer-setup-hook #'marginalia--minibuffer-setup)

(after-load! marginalia
  (marginalia-mode)

  (alist-delq! marginalia-command-categories recentf-open)

  (alist-setq! marginalia-prompt-categories
    "--gpg-sign=" 'gpg-key)

  (defun marginalia-annotator-cat-inherit (cat)
    "Return annotation function for category CAT.
Categories without their own annotator inherit from their
`completion-category-parents'."
    (pcase (car (alist-get cat marginalia-annotators))
      ('none #'ignore)
      ('builtin nil)
      ;; FIXME: consider annotation-functions from
      ;; completion-category-default and completion-category-overrides
      ('nil (cl-loop for p in (get cat 'completion-category-parents)
                     thereis (marginalia--annotator p)))
      (fun fun)))

  (setq! marginalia-annotator-function #'marginalia-annotator-cat-inherit))

;; Marginalia and embark expects recentf to be files.
(define-completion-category 'recentf '(file)
  "Completion category for `recentf'."
  :cycle-sort-function #'identity
  :display-sort-function #'identity)

;; The following completion categories are used by marginalia and are
;; not built-in to Emacs.  Let them inherit from built-in categories.

(define-completion-category 'symbol '(symbol-help)
  "Completion category for symbols.")

(define-completion-category 'function '(symbol)
  "Completion category for functions.")

(define-completion-category 'command '(function)
  "Completion category for commands.")

(define-completion-category 'variable '(symbol)
  "Completion category for variables.")

(define-completion-category 'minor-mode '(function)
  "Completion category for minor modes.")

(define-completion-category 'face '(symbol)
  "Completion category for Faces.")

;;;; cursor-intangible

(add-hook 'minibuffer-setup-hook #'cursor-intangible-mode)

;; Prevent typing before the prompt.
(setq! minibuffer-prompt-properties '(read-only t face minibuffer-prompt cursor-intangible t))


;;;; corfu

(setq completion-cycle-threshold nil
      tab-always-indent 'complete
      text-mode-ispell-word-completion nil
      read-extended-command-predicate #'command-completion-default-include-p)

(define-advice completion-in-region (:before (&rest _) corfu)
  (require 'corfu))

(autoload 'corfu--minibuffer-on "corfu")
(add-hook 'minibuffer-setup-hook #'corfu--minibuffer-on 100)

(defvar corfu-map)
(after-load! corfu
  (advice-remove 'completion-in-region 'corfu)
  (fmakunbound 'completion-in-region@corfu)
  (require 'orderless)
  (setq corfu-cycle t
        corfu-preselect 'prompt)
  ;; By default corfu is only enabled in minibuffer which has local
  ;; binding for `completion-at-point-functions'.  The following
  ;; lambda enables corfu in all minibuffers as long as no completion
  ;; UI is active, see [[info:corfu#Completing in the minibuffer][corfu#Completing in the minibuffer]].
  (setq global-corfu-minibuffer
        (lambda ()
          (not (or (bound-and-true-p mct--active)
	           (bound-and-true-p vertico--input)
	           (eq (current-local-map) read-passwd-map)))))
  (setq corfu-quick1 "htnsd"
        corfu-quick2 "ueoai")
  (global-corfu-mode)
  (corfu-history-mode)
  (corfu-echo-mode)
  ;; FIXME: sometimes `corfu-popupinfo-map' is not correctly removed
  ;; from `minor-mode-overriding-map-alist'.
  (corfu-popupinfo-mode)
  (define-keymap :keymap corfu-map
    "M-m"       #'corfu-move-to-minibuffer
    "SPC"       #'corfu-insert-separator
    "C-q"       #'corfu-quick-insert
    "M-q"       #'corfu-quick-complete
    "TAB"       #'corfu-next
    "S-TAB"     #'corfu-previous
    "<backtab>" #'corfu-previous)

  (add-to-list 'corfu-continue-commands #'corfu-move-to-minibuffer))

(defun corfu-move-to-minibuffer ()
  (interactive)
  (pcase completion-in-region--data
    (`(,beg ,end ,table ,pred ,extras)
     (let ((completion-extra-properties extras)
           completion-cycle-threshold completion-cycling)
       (consult-completion-in-region beg end table pred)))))

;;;;; Disable corfu-auto when using input methods

(defvar +corfu-auto-saved nil)
(defun +corfu-auto-suspend ()
  (when (boundp 'corfu-auto)
    (setq-local +corfu-auto-saved corfu-auto)
    (setq-local corfu-auto nil)))
(defun +corfu-auto-restore ()
  (if (boundp 'corfu-auto)
      (setq-local corfu-auto +corfu-auto-saved)))

(add-hook 'input-method-activate-hook '+corfu-auto-suspend)
(add-hook 'input-method-deactivate-hook '+corfu-auto-restore)

;;;; cape

(add-hook 'completion-at-point-functions #'cape-dabbrev)
(add-hook 'completion-at-point-functions #'cape-file)
(add-hook 'completion-at-point-functions #'cape-elisp-block)
(add-hook 'completion-at-point-functions #'cape-keyword 50)

;;;; dabbrev

(defvar dabbrev-ignored-buffer-regexps)
(defvar dabbrev-ignored-buffer-modes)
(after-load! dabbrev
  (add-to-list 'dabbrev-ignored-buffer-regexps "\\` ")
  (add-to-list 'dabbrev-ignored-buffer-modes 'doc-view-mode)
  (add-to-list 'dabbrev-ignored-buffer-modes 'pdf-view-mode)
  (add-to-list 'dabbrev-ignored-buffer-modes 'tags-table-mode))

;;;; hippie-expand

(setq! hippie-expand-try-functions-list
       '(try-expand-dabbrev
    	 try-expand-dabbrev-all-buffers
    	 try-expand-dabbrev-from-kill
    	 try-expand-line
    	 try-expand-line-all-buffers
    	 try-expand-list
    	 try-expand-list-all-buffers
    	 try-complete-file-name-partially
    	 try-complete-file-name
    	 try-expand-all-abbrevs
    	 try-complete-lisp-symbol-partially
    	 try-complete-lisp-symbol))

;;;; tempel

(defun tempel-setup-capf ()
  (setq-local completion-at-point-functions
              (cons #'tempel-expand
                    completion-at-point-functions)))
(add-hook 'conf-mode-hook 'tempel-setup-capf)
(add-hook 'prog-mode-hook 'tempel-setup-capf)
(add-hook 'text-mode-hook 'tempel-setup-capf)

(declare-function tempel--templates "ext:tempel.el")
(defun tempel-include (elt)
  (when (eq (car-safe elt) 'i)
    (if-let* ((template (alist-get (cadr elt) (tempel--templates))))
        (cons 'l template)
      (message "Template %s not found" (cadr elt))
      nil)))
(after-load! tempel
  (setq tempel-path (concat user-emacs-directory "/templates/*.eld"))
  (add-to-list 'tempel-user-elements #'tempel-include))

(add-hook 'abbrev-mode-hook #'tempel-abbrev-mode)


;;;; embark

(defun +embark-dwim-mouse-set-point ()
  "Set point to the position of the mouse event, if any."
  (when (mouse-event-p last-command-event)
    (mouse-set-point last-command-event)))

(add-hook 'embark-dwim-before-hook #'+embark-dwim-mouse-set-point)

(defun +embark/find-file-as-root (file)
  "Find FILE as root."
  (interactive "fFind file as root: ")
  (let* ((absolute-file-name (expand-file-name file))
         (remote (file-remote-p absolute-file-name))
         sudo-file-name)
    (cond (remote
           (let ((method (file-remote-p absolute-file-name 'method))
                 (user (file-remote-p absolute-file-name 'user))
                 (host (file-remote-p absolute-file-name 'host))
                 (localname (file-remote-p absolute-file-name 'localname)))
             (when (equal method "scp")
               (setq method "ssh"))
             (if (or (equal user "root") (equal method "sudo"))
                 (setq sudo-file-name absolute-file-name)
               (setq sudo-file-name (concat "/" method ":" user "@" host "|sudo::" localname)))))
          (t (setq sudo-file-name (concat "/sudo::" absolute-file-name))))
    (find-file sudo-file-name)))

(declare-function bookmark-prop-get "bookmark.el")
(defun +embark/browse-url-open-bookmark (bookmark)
  "Open BOOKMARK with `browse-url'."
  (browse-url (or (bookmark-prop-get bookmark 'location)
                  (bookmark-prop-get bookmark 'filename)
                  (user-error "Bookmark `%s' doesn't have a location" bookmark))))

(defun +embark/apply-ansi-color (beg end &optional use-overlays)
  "Apply ansi color sequence on the text from BEG to END.

When interactive, prefix-argument means to use overlays instead of text
properties, if supported.  Elisp code can achieve this with non-nil
value for USE-OVERLAYS."
  (interactive "*r\nP")
  (if (fboundp 'xterm-color-colorize-buffer)
      (save-restriction
        (narrow-to-region beg end)
        (xterm-color-colorize-buffer use-overlays))
    (dlet ((ansi-color-apply-face-function
            (if use-overlays #'ansi-color-apply-overlay-face
              #'ansi-color-apply-text-property-face)))
      (ansi-color-apply-on-region beg end))))

(defun embark-inject (str-or-list)
  "Replace the contents of the active minibuffer with STR.
If there is no active minibuffer, signal an error."
  (let ((win (active-minibuffer-window)))
    (unless win
      (user-error "No active minibuffer"))
    (select-window win)
    (delete-minibuffer-contents)
    (if (stringp str-or-list)
        (insert str-or-list)
      (let ((separator (or (get-text-property 0 'separator crm-separator)
                           (cl-loop for s in '(" " ":" "\t" ";" "." "-")
                                    thereis (string-match-p crm-separator s)))))
        (cl-loop for str in str-or-list
                 for sep = "" then separator
                 do (insert sep str))))))

(defun embark-inject-variable-value (var)
  "Replace the minibuffer contents with the value of VAR."
  (interactive "SVariable: ")
  (embark-inject (string-trim (pp-to-string (symbol-value var)))))

(defun +embark/search-web (query)
  (interactive "sQuery: ")
  (browse-url (format "https://kagi.com/search?q=%s" query)))

(setq! prefix-help-command #'embark-prefix-help-command)

(defun embark-kmacro-target ()
  "Target a textual kmacro in braces."
  (save-excursion
    (let ((beg (progn (skip-chars-backward "^{}\n") (point)))
          (end (progn (skip-chars-forward "^{}\n") (point))))
      (when (and (eq (char-before beg) ?{) (eq (char-after end) ?}))
        `(kmacro ,(buffer-substring-no-properties beg end)
                 . (,(1- beg) . ,(1+ end)))))))

(defun embark-kmacro-run (arg kmacro)
  (interactive "p\nsKmacro: ")
  (kmacro-call-macro arg t nil (kbd kmacro)))

(defun embark-kmacro-save (kmacro)
  (interactive "sKmacro: ")
  (kmacro-push-ring)
  (setq last-kbd-macro (kbd kmacro)))

(defun embark-kmacro-name (kmacro name)
  (interactive "sKmacro: \nSName: ")
  (let ((last-kbd-macro (kbd kmacro)))
    (kmacro-name-last-macro name)))

(defun embark-kmacro-bind (kmacro)
  (interactive "sKmacro: \n")
  (let ((last-kbd-macro (kbd kmacro)))
    (kmacro-bind-to-key nil)))

(define-advice eww-bookmark-jump (:filter-args (args) normalize)
  (let ((bookmark (car args)))
    (list
     (if (bookmark-prop-get bookmark 'location)
         bookmark
       (append
        (bookmark-get-bookmark-record bookmark)
        `((location . ,(or (bookmark-prop-get bookmark 'filename)
                           (bookmark-prop-get bookmark 'page)))))))))

(after-load! embark
  (setq embark-help-key "C-h")
  (setq embark-cycle-key "C-.")
  (setq embark-prompter #'embark-keymap-prompter)
  (setq embark-mixed-indicator-delay 2)
  (setq embark-indicators '(embark-mixed-indicator
                            embark-highlight-indicator
                            embark-isearch-highlight-indicator))
  (when-let* (((not (memq 'embark-kmacro-target embark-target-finders)))
              (x (memq 'embark-target-guess-file-at-point embark-target-finders))
              (new-tail (cons (car x) (cdr x))))
    (setcar x 'embark-kmacro-target)
    (setcdr x new-tail))

  (defvar-keymap embark-kmacro-map
    :doc "Actions on kmacros."
    :parent embark-general-map
    "RET" #'embark-kmacro-run
    "s" #'embark-kmacro-save
    "n" #'embark-kmacro-name
    "b" #'embark-kmacro-bind)

  (alist-setq! embark-keymap-alist
    kmacro '(embark-kmacro-map))

  (add-to-list 'embark-multitarget-actions #'embark-inject)

  (keymap-set embark-general-map "J" #'embark-inject)
  (keymap-set embark-general-map "\\" #'embark-history-remove)
  (keymap-set embark-general-map "W" `("Search web" . ,#'+embark/search-web))
  (keymap-set embark-url-map "X" #'xwidget-webkit-browse-url)
  (keymap-set embark-file-map "#" '+embark/find-file-as-root)
  (keymap-set embark-file-map "r" 'find-file-read-only)
  (keymap-set embark-file-map "V" 'view-file)
  (keymap-set embark-bookmark-map "W" 'eww-bookmark-jump)
  (keymap-set embark-bookmark-map "u" '+embark/browse-url-open-bookmark)
  (keymap-set embark-region-map "[" '+embark/apply-ansi-color)
  (keymap-set embark-variable-map "I" #'embark-inject-variable-value))

;;;; consult

(after-load! comint
  (define-keymap :keymap comint-mode-map
    "M-h" #'cape-history
    "M-r" #'consult-history))

(after-load! consult
  (alist-setq! consult-mode-histories
    eat-mode `(eat--line-input-ring
               eat--line-input-ring-index
               ,(lambda ()
                  (goto-char (eat-term-end eat-terminal)))))
  (add-hook 'consult-after-jump-hook #'pulse-momentary-highlight-one-line))

(setq! register-preview-delay 0.5)
(setq! register-preview-function #'consult-register-format)

(advice-add #'register-preview :override #'consult-register-window)


;; Use `orderless-compile' as the `consult''s default regexp compiler.

(declare-function orderless-compile "ext:orderless.el" (arg1 &optional arg2 arg3))
(declare-function orderless--highlight "ext:orderless.el" (arg1 arg2 arg3))
(declare-function consult--convert-regexp "ext:consult.el" (arg1 arg2))

(defvar orderless-match-faces)
(defun +consult--orderless-regexp-compiler (input type &rest _config)
  (setq input (cdr (orderless-compile input)))
  (cons
   (mapcar (lambda (r) (consult--convert-regexp r type)) input)
   (lambda (str)
     (let ((orderless-match-faces orderless-match-faces))
       (setq orderless-match-faces (vconcat '(consult-highlight-match) orderless-match-faces))
       (orderless--highlight input t str)))))


(declare-function consult--buffer-file-hash "ext:consult")
(declare-function consult--fast-abbreviate-file-name "ext:consult")
(defvar consult-source-file-cache
  `( :name     "FileCache"
     :narrow   ?C
     :hidden   t
     :category file
     :face     consult-file
     :history  file-name-history
     :state    ,#'consult--file-state
     :enable   ,(lambda () (bound-and-true-p file-cache-alist))
     :items
     ,(lambda ()
        (let ((ht (consult--buffer-file-hash))
              items)
          (pcase-dolist (`(,file ,dir) (bound-and-true-p file-cache-alist) (nreverse items))
            (setq file (concat dir file))
            (unless (gethash file ht)
              (push (consult--fast-abbreviate-file-name file) items))))))
  "Source for `consult-buffer' for file cache.")


(defvar consult-source-xwidget-webkit-buffer
  `( :name     "Xwidget Webkit"
     :narrow   ?x
     :hidden   t
     :category buffer
     :face     consult-buffer
     :history  buffer-name-history
     :state    ,#'consult--buffer-state
     :enabled  ,(lambda () (featurep 'xwidget))
     :items
     ,(lambda ()
        (consult--buffer-query
         :sort 'visibility
         :predicate (apply-partially #'buffer-match-p
                                     '(derived-mode . xwidget-webkit-mode))
         :as #'consult--buffer-pair
         :exclude nil)))
  "Source for `consult-buffer' for Xwidget webkit buffers.")

(defvar consult-source-view
  `( :name    "View"
     :narrow   ?v
     :hidden   t
     :category bookmark
     :face     consult-bookmark
     :items    ,(lambda () (seq-filter (lambda (bmk)
                                    (eq (bookmark-get-handler bmk) 'bookmark-view-handler))
                                  (bookmark-all-names)))
     :state    ,#'consult--bookmark-state)
  "Source for `consult-buffer' for bookmarked window configurations.")

(defvar agent-shell--state)

(with-no-compile!
  (defun consult-source-agent-shell--annotate (cand)
    "Annotate agent-shell buffer candidate CAND with its status and title."
    (when-let* ((buffer (get-buffer cand)))
      (marginalia--fields
       ((marginalia--buffer-status buffer))
       ((with-current-buffer buffer
          (let ((title (string-trim
                        (car (split-string
                              (or (map-nested-elt agent-shell--state
                                                  '(:session :title))
                                  "")
                              "\n")))))
            (propertize title
                        'face 'agent-shell-session-title))))))))

(defvar consult-source-agent-shell
  `( :name    "Agent-shell"
     :narrow   ?a
     :category agent-shell
     :hidden   t
     :face     agent-shell-buffer-name
     :history  buffer-name-history
     :state    ,#'consult--buffer-state
     :enabled  ,(lambda () (featurep 'agent-shell))
     :annotate ,#'consult-source-agent-shell--annotate
     :items
     ,(lambda () (consult--buffer-query :mode 'agent-shell-mode
                                   :sort 'visibility
                                   :as #'consult--buffer-pair)))
  "Source for `consult-buffer' for `agent-shell-mode' buffers.
The source is hidden by default and can be summoned via its narrow key.")

(defvar consult-source-project-agent-shell
  `( :name    "Project Agent-shell"
     :narrow   ?a
     :category agent-shell
     :hidden   t
     :face     agent-shell-buffer-name
     :history  buffer-name-history
     :state    ,#'consult--buffer-state
     :enabled  ,(lambda () (featurep 'agent-shell))
     :annotate ,#'consult-source-agent-shell--annotate
     :items
     ,(lambda ()
        (when-let* ((root (consult--project-root)))
          (consult--buffer-query :directory root
                                 :mode 'agent-shell-mode
                                 :sort 'visibility
                                 :as #'consult--buffer-pair))))
  "Source for `consult-buffer' for `agent-shell-mode' buffers.
The source is hidden by default and can be summoned via its narrow key.")

(defvar consult-source-compilation-buffer
  `( :name "Compilation"
     :narrow ?c
     :category buffer
     :hidden t
     :face consult-buffer
     :history buffer-name-history
     :state ,#'consult--buffer-state
     :enabled ,(lambda () (featurep 'compile))
     :items
     ,(lambda () (consult--buffer-query :sort 'visibility
                                   :as #'consult--buffer-pair
                                   :predicate #'compilation-buffer-p))))

(defvar consult-source-project-compilation-buffer
  `( :name "Compilation"
     :narrow ?c
     :category buffer
     :hidden t
     :face consult-buffer
     :history buffer-name-history
     :state ,#'consult--buffer-state
     :enabled ,(lambda () (featurep 'compile))
     :items
     ,(lambda ()
        (when-let* ((root (consult--project-root)))
          (consult--buffer-query :sort 'visibility
                                 :directory root
                                 :as #'consult--buffer-pair
                                 :predicate #'compilation-buffer-p)))))

(after-load! consult
  (setq consult-preview-key "M-.")
  (setq consult-narrow-key "<")
  (setq consult-widen-key ">")
  (setq! consult--regexp-compiler #'+consult--orderless-regexp-compiler)
  (add-to-list 'consult-buffer-sources 'consult-source-file-cache t)
  (add-to-list 'consult-buffer-sources 'consult-source-xwidget-webkit-buffer t)
  (add-to-list 'consult-buffer-sources 'consult-source-view t)
  (add-to-list 'consult-buffer-sources 'consult-source-agent-shell t)
  (add-to-list 'consult-buffer-sources 'consult-source-compilation-buffer t)

  (add-to-list 'consult-project-buffer-sources 'consult-source-project-agent-shell t)
  (add-to-list 'consult-project-buffer-sources 'consult-source-project-compilation-buffer t)


  ;; consult-customize is a macro and is not autoloaded
  (with-no-compile!
    (consult-customize
     consult-line
     consult-focus-lines consult-keep-lines
     consult-imenu
     consult-source-buffer
     consult-source-project-buffer
     consult-source-buffer-register
     consult-global-mark
     consult-mark
     :preview-key '(:debounce 0.2 any)
     consult-history
     :category (and (minibufferp)
                    (pcase minibuffer-history-variable
                      ('extended-command-history 'command)
                      ('buffer-name-history 'buffer)
                      ('face-name-history 'face)
                      ('read-envvar-name-history 'environment-variable)
                      ('bookmark-history 'bookmark)
                      ('file-name-history 'file)
                      (_ 'consult-history)))
     consult-xref
     consult-ripgrep consult-grep consult-git-grep consult-ugrep
     consult-theme
     :preview-key '(:debounce 0.4 any)
     consult-source-file-register
     :preview-key '(:debounce 0.4 any)
     consult-source-recent-file
     :enabled (lambda () (recentf-mode 1) t)))

  ;; url-only bookmark type
  (cl-pushnew #'url-bookmark-jump (cddr (assoc ?w consult-bookmark-narrow)))

  (cl-pushnew #'eat-bookmark-jump (cddr (assoc ?s consult-bookmark-narrow)))
  (cl-pushnew #'pdf-view-mode (cddr (assoc ?d consult-bookmark-narrow)))
  (cl-pushnew #'reader-bookmark-jump (cddr (assoc ?d consult-bookmark-narrow)))

  (add-to-list 'consult-bookmark-narrow '(?t "Tab" tab-bookmark-handler))
  (add-to-list 'consult-bookmark-narrow '(?V "View" bookmark-view-handler))
  (add-to-list 'consult-bookmark-narrow '(?g "Magit" magit--handle-bookmark))
  (add-to-list 'consult-bookmark-narrow '(?c "Compilation" compilation-bookmark-jump))
  (add-to-list 'consult-bookmark-narrow '(?D "Dired" dired-bookmark-jump))
  (add-to-list 'consult-bookmark-narrow '(?T "Telega" telega-chat-bookmark-handler telega-root-bookmark-handler))
  (add-to-list 'consult-bookmark-narrow '(?o "Org-link" org-link-bookmark-jump))

  ;; filter internal buffers
  (add-to-list 'consult-buffer-filter
               (rx (or (seq bot "*EGLOT " (+ nonl) (or "stderr" "output" "events") "*" eot)
                       (seq bot "magit-process: " (+ nonl) eot)
                       (seq bot "*xwidget-webkit: " (+ nonl) eot)
                       (seq bot (+ nonl) ".~" (repeat 7 (in "a-f0-9")) "~" eot)
                       (seq bot (or "*Async-native-compile-log*" "nix-edit" "*envrc*"
                                    "*Compile-Log*" "*Pp Eval Output*" "*log-edit-files*"
                                    "*Messages*" "*Warnings" ".newsrc-dribble")
                            eot)))))

;;;; Consult-Dir

(defun consult-dir-bookmark-dirs-dired ()
  "Return bookmarked directories as consult-dir candidates."
  (bookmark-maybe-load-default-file)
  (let (dirs)
    (dolist (cand bookmark-alist)
      (when-let* (((memq (bookmark-get-handler cand) '(nil dired-bookmark-jump)))
                  (file (bookmark-get-filename cand))
                  ((if (file-remote-p file)
                       (string-suffix-p "/" file)
                     (file-directory-p file))))
        (push (propertize (car cand) 'consult--type ?f) dirs)))
    (nreverse dirs)))

(setq! consult-dir-bookmark-dirs-function #'consult-dir-bookmark-dirs-dired)

;;;; Prescent

(after-load! prescient
  (prescient-persist-mode))

(define-advice vertico-prescient--remember-minibuffer-contents (:around (orig) password)
  (unless (bound-and-true-p read-passwd-mode)
    (funcall orig)))

(after-load! vertico
  ;; disable prescient's filtering since we use orderless
  (setq vertico-prescient-enable-filtering nil)
  (vertico-prescient-mode))

(after-load! corfu
  (setq corfu-prescient-enable-filtering nil)
  (corfu-prescient-mode))

(setq! completion-preview-sort-function #'prescient-completion-sort)

;;;; Minibuffer abstraction

(cl-defgeneric minibuffer-selected-candidate ()
  (or (completion--selected-candidate)
      (car (completion-all-sorted-completions))))

(cl-defmethod minibuffer-selected-candidate (&context (vertico-mode (eql t)))
  (vertico--candidate))

(provide 'dotemacs-completion)
;;; dotemacs-completion.el ends here
