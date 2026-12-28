;;; emacs-builtins.el --- Built-in Package Configuration  -*- lexical-binding: t; -*-

(use-package emacs
  :ensure nil
  :demand
  :init
  (defvar-keymap global-leader-map :doc "Global leader keymap.")
  (defvar-keymap quick-edit-map :doc "Keymap for copy/cut, line and region commands.")
  (keymap-set global-map "C-x SPC" global-leader-map)
  (keymap-set global-map "M-Y" quick-edit-map)
  (keymap-set global-leader-map "g" goto-map)
  (keymap-set global-leader-map "s" search-map)
  (defun terminal-disable-background ()
    "Drops background face when terminal mode."
    (interactive)
    (unless (display-graphic-p)
      (set-face-background 'default "unspecified-bg" (selected-frame))))
  (defun open-packages-dired ()
    (interactive)
    (dired (locate-user-emacs-file "lisp/")))
  (defun open-custom-file ()
    (interactive)
    (if (boundp 'custom-file)
        (find-file custom-file)))
  (defun absolute-file-name ()
    "Absolute path to file."
    (expand-file-name (buffer-file-name)))
  (defun copy-value (value)
    (kill-new value)
    (message "Copied %s" value))
  (defun copy-absolute-file-name ()
    "Copy absolute file path of current buffer."
    (interactive)
    (copy-value (absolute-file-name)))
  (defun relative-file-name ()
    "Relative from project or cwd directory."
    (if-let* ((file-name (buffer-file-name)))
        (file-relative-name file-name (or (project-directory) default-directory))))
  (defun copy-relative-file-name ()
    "Copy file path of current buffer relative to project directory."
    (interactive)
    (copy-value (relative-file-name)))
  (defun reload-emacs ()
    (interactive)
    (load (locate-user-emacs-file "init.el") :no-error-if-file-is-missing))
  :bind
  ( :map global-map
    ("RET" . newline-and-indent)
    ("M-RET" . indent-new-comment-line)
    ("<backtab>" . prog-fill-reindent-defun)
    ("C-z" . nil) ;; Prevent accidental minimize
    ("M-SPC" . cycle-spacing)
    ("M-l" . downcase-dwim)
    ("M-u" . upcase-dwim)
    ("M-c" . capitalize-dwim)
    ("M-j" . join-line)
    ("M-J" . duplicate-line) ;; duplicate-dwim unexpectedly copies selected regions
    ("M-n" . forward-paragraph)
    ("M-p" . backward-paragraph)
    ("C-M-h" . mark-sexp)
    ("C-M-d" . delete-pair)
    ([remap kill-sentence]      . kill-sexp)
    ([remap backward-sentence]  . backward-sexp)
    ([remap forward-sentence]   . forward-sexp))
  ( :map quick-edit-map
    ("F" . copy-absolute-file-name)
    ("f" . copy-relative-file-name))
  ( :map global-leader-map
    ;; Modes
    ("m S" . auto-save-visited-mode)
    ("m L" . toggle-truncate-lines)
    ("m F" . auto-fill-mode)
    ("m v" . visual-line-mode)
    ;; Open Apps
    ("o c" . calendar)
    ;; Settings (Look & Feel)
    (", +" . global-text-scale-adjust)
    (", ," . open-custom-file)
    (", <" . open-packages-dired)
    (", =" . balance-windows-area)
    (", F" . toggle-frame-fullscreen)
    (", R" . restart-emacs)
    (", f" . toggle-frame-maximized)
    (", Q" . save-buffers-kill-terminal)
    (", r" . reload-emacs))
  ( :map goto-map
    ("SPC" . switch-to-buffer)
    ("'" . mode-line-other-buffer)
    ("," . xref-go-back)
    ("<" . xref-go-forward)
    ("." . xref-find-definitions)
    (">" . xref-find-apropos)
    ("/" . xref-find-references)
    (":" . goto-line)
    (";" . scratch-buffer)
    ("d" . dired-jump)
    ("f" . find-file)
    ("h" . eldoc))
  :custom
  (fill-column 100)
  (undo-limit (* 13 160000))
  (undo-strong-limit (* 13 240000))
  (undo-outer-limit (* 13 24000000))
  (use-file-dialog nil)
  (visible-bell nil)
  (window-combination-resize t)
  (window-resize-pixelwise nil)
  (url-configuration-directory (expand-cache-path "url/"))
  (switch-to-buffer-obey-display-actions t)
  (shr-use-colors nil)
  (set-mark-command-repeat-pop t) ; So we can use C-u C-SPC C-SPC C-SPC... instead of C-u C-SPC C-u C-SPC...
  (ad-redefinition-action 'accept)
  (auto-window-vscroll nil)
  (confirm-kill-emacs 'y-or-n-p)
  (delete-pair-blink-delay 0)
  (delete-pair-push-mark t)                   ; EMACS-31 for easy subsequent C-x C-x
  (display-time-default-load-average nil)
  (duplicate-line-final-position 1)
  (debugger-stack-frame-as-list t)
  (eval-expression-print-length nil)
  (fast-but-imprecise-scrolling t)
  (resize-mini-windows 'grow-only)
  (frame-resize-pixelwise t)
  (browse-url-secondary-browser-function 'eww-browse-url) ; C-u C-c RET on URLs open in EWW
  (find-ls-option '("-exec ls -ldh {} +" . "-ldh"))  ; find-dired results with human readable sizes
  (history-delete-duplicates t)
  (history-length 1000)
  (ielm-history-file-name (expand-cache-path "ielm-history.eld")) ; EMACS-31
  (kill-region-dwim 'emacs-word)
  (multisession-directory (expand-cache-path "multisession/"))
  (inhibit-startup-message t)
  (initial-major-mode 'fundamental-mode)  ; default mode for the *scratch* buffer
  (initial-scratch-message nil)
  (kill-do-not-save-duplicates t)
  (max-mini-window-height 0.2)
  (next-error-find-buffer-function 'next-error-buffer-unnavigated-current)
  (next-error-highlight 1.0)
  (next-error-highlight-no-select 1.0)
  (next-error-message-highlight t)
  (next-error-recenter '(4))
  (require-final-newline t)
  (read-answer-short t)
  (ring-bell-function 'ignore)
  (scroll-conservatively most-positive-fixnum)
  (scroll-margin 1)
  (scroll-preserve-screen-position t)
  (tab-always-indent t)
  (use-dialog-box nil)
  (use-short-answers t)
  (tab-width 4)
  (vc-follow-symlinks t)
  (vc-display-status 'no-backend)
  (read-extended-command-predicate #'command-completion-default-include-p)
  (auto-save-list-file-prefix (expand-cache-path "auto-saves/sessions/"))
  (auto-save-file-name-transforms `((".*" ,(expand-cache-path "auto-saves/") t)))
  :hook
  (special-mode . hl-line-mode)
  (server-after-make-frame . terminal-disable-background)
  (emacs-startup-hook . terminal-disable-background)
  :config
  (xterm-mouse-mode 1)
  (global-set-key (kbd "<mouse-4>") 'scroll-down-line)
  (global-set-key (kbd "<mouse-5>") 'scroll-up-line)
  (add-to-list 'default-frame-alist '(height . 40))
  (add-to-list 'default-frame-alist '(width . 120))
  (blink-cursor-mode -1)
  (modify-coding-system-alist 'file "" 'utf-8)
  (setq-default cursor-type 'bar)
  (setq-default indent-tabs-mode nil) ;; use spaces instead of tabs
  ;; "…" renders two columns wide in the font, misaligning truncated tables
  (setq truncate-string-ellipsis "...")
  ;; (desktop-save-mode t) ;; CPU heavy when loading many buffers under LSP
  (electric-indent-mode t)
  (column-number-mode -1)
  (global-so-long-mode t)
  (file-name-shadow-mode t)
  (line-number-mode t)
  ;; (repeat-mode t) ;; Sometimes gets in the way.
  (window-divider-mode t))

(use-package abbrev
  :disabled ;; yasnippet much better
  :ensure nil
  :custom
  (save-abbrevs nil))

;; password authentication service
;; To reload authinfo:
;; (auth-source-forget-all-cached)
(use-package auth-source
  :ensure nil
  :defer
  :custom
  (epg-pinentry-mode 'loopback)
  (auth-sources '("~/.authinfo" "~/.authinfo.gpg")))

(use-package autorevert
  :ensure nil
  :defer 2
  :custom
  (auto-revert-remote-files nil)   ;; t makes tramp slow
  (auto-revert-verbose t)
  (auto-revert-avoid-polling t)
  (global-auto-revert-non-file-buffers t)
  :config
  (global-auto-revert-mode t))

(use-package bookmark
  :ensure nil
  :defer
  :bind ( :map goto-map
          ("m" . bookmark-jump)
          ("M" . bookmark-set-no-overwrite))
  :custom
  (bookmark-menu-length 80)
  (bookmark-search-size 20)
  (bookmark-default-file (expand-cache-path "bookmarks")))

(use-package calc
  :ensure nil
  :bind
  ( :map global-leader-map
    ("o *" . calc)
    :map calc-mode-map
    ("i" . nil))
  :hook
  (calc-mode . meow-mode-off)
  :config
  ;; Calc mode vars are plain defvars (not defcustoms), so :custom won't apply.
  (setq calc-group-digits t
        calc-window-height 12
        calc-display-trail nil))

(use-package compile
  :ensure nil
  :bind
  ( :map global-leader-map
    ("k K" . compile)
    ("k k" . project-compile)
    ("k g" . recompile))
  :custom
  (ansi-color-for-compilation-mode t)
  (compilation-always-kill t)
  (compilation-context-lines 10)
  (compilation-error-regexp-alist '())
  (compilation-error-regexp-alist-alist '())
  (compilation-max-output-line-length 121)
  (compilation-scroll-output 'first-error)
  (compilation-search-path '(nil)) ;; directories to search for files
  (compilation-skip-threshold 2) ;; skip warnings and info with next-error
  (compilation-window-height nil)
  :hook
  (compilation-filter . ansi-color-compilation-filter)
  (compilation-mode . hl-line-mode)
  :config
  ;; Make dir local variables work in compilation buffers
  (add-hook 'compilation-mode-hook 'hack-dir-local-variables-non-file-buffer)
  ;; options: file-group-num, line-group-num, col-group-num, type, hyperlink
  ;; (add-to-list 'compilation-error-regexp-alist 'failure-newline-target)
  (add-to-list 'compilation-error-regexp-alist-alist
               '(failure-newline-target
                 "^Failure:\n.*\\[\\([^:]+\\):\\([0-9]+\\)?\\]" 1 2 nil nil 1))
  ;; (add-to-list 'compilation-error-regexp-alist 'simple-spaced-target)
  (add-to-list 'compilation-error-regexp-alist-alist
               '(simple-spaced-target
                 "^ +\\([A-Za-z0-9/][^ (]*\\):\\([1-9][0-9]*\\)" 1 2 nil nil 1)))

(use-package custom
  :ensure nil
  :hook
  (custom-mode . hl-line-mode)
  :bind ( :map global-leader-map
          (", c g" . customize-group)
          (", c m" . customize-mode)
          (", c /" . customize-apropos)
          (", c v" . customize-variable)
          (", c o" . customize-option)
          (", c t" . customize-themes)
          (", t" . load-theme)))

(use-package dictionary
  :ensure nil
  :bind
  ( :map global-map
    ("M-#" . dictionary-search))
  :custom
  (dictionary-server "dict.org"))

(use-package diff-mode
  :ensure nil
  :defer
  :commands (diff diff-mode)
  :custom
  (diff-default-read-only t)
  (diff-advance-after-apply-hunk t)
  (diff-update-on-the-fly t)
  (diff-font-lock-syntax 'hunk-also)
  (diff-font-lock-prettify nil)
  :bind
  ( :map global-leader-map
    ("o d d" . diff-buffers)
    ("o d f" . diff)
    ("o d b" . diff-backup))
  ( :map diff-mode-map
    ("M-o" . nil)))

(use-package dired
  :ensure nil
  :defer
  :custom
  (dired-auto-revert-buffer t)
  (dired-dwim-target t)
  (dired-hide-details-hide-absolute-location t)
  (dired-kill-when-opening-new-dired-buffer t)
  ;; (dired-listing-switches "-alh --group-directories-first") ;; brew install coreutils
  (dired-listing-switches "-alh")
  (dired-recursive-copies 'always)
  (dired-recursive-deletes 'always)
  (image-dired-dir (expand-cache-path "image-dired"))
  :hook
  (dired-mode . hl-line-mode))

(use-package display-line-numbers
  :ensure nil
  :defer
  :bind
  ( :map global-leader-map
    ("m n" . display-line-numbers-mode))
  :custom
  (display-line-numbers-type t)
  (display-line-numbers-width 4)
  (display-line-numbers-widen t)
  :hook
  ((text-mode prog-mode) . display-line-numbers-mode))

(use-package display-fill-column-indicator
  :ensure nil
  :defer
  :bind
  ( :map global-leader-map
    ("m c" . display-fill-column-indicator-mode))
  :custom
  (display-fill-column-indicator-warning nil))

(use-package doc-view
  :ensure nil
  :defer
  :custom
  (doc-view-resolution 200))

(use-package edebug
  :ensure nil
  :custom
  (edebug-print-length nil)
  (edebug-print-level nil)
  (edebug-unwrap-results t)
  (edebug-save-displayed-buffer-points t)
  (edebug-sit-on-break nil)
  (edebug-initial-mode 'step)
  :bind
  ( :map edebug-mode-map
    ("c" . edebug-go-mode)
    ("C" . edebug-Go-nonstop-mode)
    ("n" . edebug-step-mode)
    ("N" . edebug-next-mode)
    ("s" . edebug-step-in)
    ("u" . edebug-step-out)
    ("b" . edebug-set-breakpoint)
    ("." . edebug-goto-here)
    ("w" . edebug-where)
    ("d" . edebug-pop-to-backtrace)
    ("'" . edebug-bounce-point)))

(use-package ediff
  :ensure nil
  :custom
  (ediff-show-clashes-only t)
  (ediff-make-buffers-readonly-at-startup nil)
  (ediff-keep-variants nil)
  (ediff-split-window-function #'split-window-horizontally)
  (ediff-window-setup-function #'ediff-setup-windows-plain)
  :bind
  ( :map global-leader-map
    ("o d D" . ediff-buffers)
    ("o d F" . ediff-files)
    ("o d B" . ediff-backup))
  :config
  (advice-add 'ediff-window-display-p :override #'ignore))

(use-package editorconfig
  :ensure nil
  :defer 2
  :config
  (editorconfig-mode t))

(use-package eshell
  :ensure nil
  :bind
  ( :map global-leader-map
    ("k e" . project-eshell)
    ("k E" . eshell))
  :custom
  (eshell-history-size 100000)
  (eshell-hist-ignoredups t)
  (eshell-directory-name (expand-cache-path "eshell")))

(use-package eglot
  :ensure nil
  :bind
  ( :map global-leader-map
    ("L" . eglot)
    ("l TAB" . eglot-format)
    ("l e" . eglot-events-buffer)
    ("l E" . eglot-stderr-buffer)
    ("l l" . eglot-reconnect)
    ("l q" . eglot-shutdown)
    ("l Q" . eglot-shutdown-all)
    ("l R" . eglot-rename)
    ("l h" . eglot-inlay-hints-mode)
    ("l d" . eglot-find-declaration)
    ("l a" . eglot-code-actions))
  :custom
  (eglot-autoshutdown t)
  (eglot-code-action-indications '(eldoc-hint)))

(use-package eldoc
  :ensure nil
  :custom
  (eldoc-help-at-pt t)
  (eldoc-echo-area-use-multiline-p 'truncate-sym-name-if-fit)
  (eldoc-echo-area-prefer-doc-buffer t)
  (eldoc-documentation-strategy 'eldoc-documentation-compose)
  :config
  (global-eldoc-mode t))

(use-package files ;; backups
  :ensure nil
  :custom
  (create-lockfiles nil)
  (backup-by-copying t)
  (backup-directory-alist `(("." . ,(expand-cache-path "backup/"))))
  (delete-by-moving-to-trash t)
  (delete-old-versions t)
  (kept-new-versions 25)
  (kept-old-versions 0)
  (make-backup-files t)
  (version-control t)
  (vc-make-backup-files t)
  (remote-file-name-inhibit-delete-by-moving-to-trash t)
  (remote-file-name-inhibit-auto-save t)
  (remote-file-name-inhibit-locks t)
  (remote-file-name-inhibit-auto-save-visited t)
  :init
  (defvar buffer-backed-up-interval (* 60 20) ;; every 20m
    "Interval seconds to backup files")
  (defvar buffer-backed-up-timestamp nil
    "Time of the last backup of this buffer.")
  (defun buffer-backed-up-maybe-reset ()
    "Set the buffer-backed-up variable to the current time every n seconds."
    (cond ((not buffer-backed-up)
           (setq-local buffer-backed-up-timestamp (current-time)))
          ((and buffer-backed-up-timestamp
                (time-less-p
                 (time-add buffer-backed-up-timestamp buffer-backed-up-interval)
                 (current-time)))
           (setq-local buffer-backed-up-timestamp (current-time))
           (setq buffer-backed-up nil))))
  :hook
  (before-save . buffer-backed-up-maybe-reset)
  :config
  (add-to-list 'save-some-buffers-action-alist
               `("d" ,(lambda (buffer) (diff-buffer-with-file (buffer-file-name buffer)))
                 "show diff between the buffer and its file")))

(use-package find-dired
  :ensure nil
  :bind ( :map search-map
          ("f" . find-name-dired)))

(use-package flymake
  :ensure nil
  :bind
  ( :map global-leader-map
    ("d D" . flymake-mode)
    ("d d" . flymake-start)
    ("d l" . flymake-show-buffer-diagnostics)
    ("d v" . flymake-running-backends)
    ("d V" . flymake-reporting-backends)
    ("d L" . flymake-show-project-diagnostics))
  :custom
  (flymake-start-on-save-buffer t)
  (flymake-no-changes-timeout 2)
  (flymake-indicator-type 'auto)
  (flymake-fringe-indicator-position 'left-fringe)
  (flymake-show-diagnostics-at-end-of-line nil)
  (flymake-margin-indicators-string
   `((error "!" compilation-error)
     (warning "?" compilation-warning)
     (note "I" compilation-info))))

(use-package flyspell
  :ensure nil
  :bind
  ( :map global-leader-map
    ("m $" . flyspell-mode))
  :custom
  (flyspell-delay 1))

(use-package ffap
  :ensure nil
  :defer)

(use-package frame
  :ensure nil
  :defer
  :bind ( :map ctl-x-5-map
          ("SPC" . select-frame-by-name)
          ("R" . set-frame-name))
  :config
  ;; Make C-x 5 o repeatable
  (defvar-keymap frame-repeat-map
    :repeat t
    "o" #'other-frame
    "n" #'make-frame
    "d" #'delete-frame))

(use-package goto-addr
  :ensure nil
  :bind
  ( :map mode-specific-map
    ("C-o" . goto-address-at-point)))

(use-package grep
  :ensure nil
  :defer
  :bind ( :map search-map
          ("g" . rgrep))
  :custom
  (grep-find-ignored-directories
   '("SCCS" "RCS" "CVS" "MCVS" ".src" ".svn" ".jj" ".git" ".hg" ".bzr" "_MTN" "_darcs" "{arch}" "node_modules" "build" "dist"))
  :config
  (when (executable-find "rg")
    (setopt grep-command "rg -nS --no-heading ")))

(use-package help
  :ensure nil
  :defer
  :bind
  ( :map help-map
    ("X" . describe-font)
    ("K" . describe-keymap)
    ("C-h" . nil) ;; accidentally pressed too often
    ("h" . nil)) ;; accidentally pressed too often
  :custom
  (help-window-keep-selected t)
  (help-window-select t))

(use-package hippie-exp
  :ensure nil
  :bind
  ( :map global-map
    ("M-I" . hippie-expand))
  :custom
  (hippie-expand-verbose t)
  (hippie-expand-try-functions-list
   '(try-expand-list
     try-expand-line
     try-expand-line-all-buffers
     try-expand-dabbrev-visible
     try-expand-dabbrev
     try-expand-dabbrev-all-buffers
     ;; try-expand-whole-kill ;; use M-y instead
     ;; try-expand-dabbrev-from-kill ;; use M-y instead
     try-complete-file-name
     try-complete-file-name-partially))
  :init
  (defun hippie-expand-case-fold-advice (orig-fun &rest args)
    "Try to do case-sensitive matching (not effective with all functions)."
    (let ((case-fold-search nil))
      (apply orig-fun args)))
  :config
  (advice-add 'hippie-expand :around #'hippie-expand-case-fold-advice))

(use-package hl-line
  :ensure nil
  :bind
  ( :map global-leader-map
    ("m h" . hl-line-mode)))

(use-package ibuffer
  :ensure nil
  :bind ( :map global-map
          ([remap list-buffers] . ibuffer))
  :custom
  (ibuffer-human-readable-size t)
  (ibuffer-expert t)
  (ibuffer-display-summary t)
  (ibuffer-use-other-window nil)
  (ibuffer-show-empty-filter-groups nil)
  (ibuffer-default-sorting-mode 'major-mode)
  (ibuffer-title-face 'font-lock-doc-face)
  (ibuffer-use-header-line t)
  (ibuffer-default-shrink-to-minimum-size nil))

(use-package icomplete
  :disabled
  :ensure nil
  :custom
  (icomplete-delay-completions-threshold 0)
  (icomplete-compute-delay 0)
  (icomplete-show-matches-on-no-input t)
  (icomplete-scroll t)
  :config
  (icomplete-vertical-mode))

(use-package imenu
  :ensure nil
  :bind ( :map goto-map
          ("i" . imenu))
  :custom
  (imenu-max-item-length 100))

(use-package isearch
  :ensure nil
  :defer
  :custom
  (isearch-allow-scroll t)
  (isearch-lazy-count t)
  (isearch-wrap-pause 'no)
  (lazy-count-prefix-format "(%s/%s) ")
  (lazy-count-suffix-format nil)
  (search-whitespace-regexp ".*?")
  :hook
  (isearch-mode-end . recenter-top-bottom))

(use-package ispell
  ;; brew install aspell
  :ensure nil
  :if (or (executable-find "aspell") (executable-find "ispell"))
  :bind
  ( :map global-map
    ("M-$" . ispell-word))
  :custom
  (text-mode-ispell-word-completion nil)
  (ispell-personal-dictionary (expand-cache-path "ispell-personal-dict.txt"))
  (ispell-extra-args '("--ignore=3" "--sug-mode=slow" "--run-together"))
  :config
  (when (executable-find "aspell")
    (setopt ispell-program-name "aspell")))

(use-package log-edit
  :ensure nil
  :defer
  :custom
  (log-edit-confirm 'changed)
  (log-edit-keep-buffer nil)
  (log-edit-require-final-newline t)
  (log-edit-setup-add-author nil))

(use-package make-mode
  :ensure nil
  :init
  (defun make-mode-setup ()
    (setq-local outline-regexp "^[A-Za-z].+:"))
  :hook
  (makefile-bsdmake-mode . make-mode-setup))

(use-package man
  :ensure nil
  :if (executable-find "man")
  :bind ( :map help-map
          ("w" . man))
  :custom
  (Man-notify-method 'aggressive) ; show and select the Man window
  (Man-width-max nil))

(use-package midnight
  ;; (clean-buffer-list)
  ;; custom: (midnight-mode 1)
  :defer
  :ensure nil
  :custom
  (midnight-delay "4:30am")              ; when it runs: a time string, or seconds after midnight
  (clean-buffer-list-delay-general 3)    ; kill buffers left untouched for this many days
  (clean-buffer-list-delay-special 3600) ; same for "special" buffers, in seconds
  (clean-buffer-list-kill-regexps '("^\\*Help\\*" "^\\*Man " "^\\*eldoc")))

(use-package minibuffer ;; and completion
  :ensure nil
  :defer
  :custom
  (enable-recursive-minibuffers nil)
  (read-buffer-completion-ignore-case t)
  (read-file-name-completion-ignore-case t)
  (completion-eager-update t)
  (completion-show-help nil)
  (completion-auto-help 'always)
  (completion-auto-select 'second-tab)
  (completion-category-defaults nil)
  (completion-cycle-threshold 3)
  (completion-ignore-case t)
  (completions-format 'one-column)
  (completions-max-height nil)
  (completions-sort 'historical)
  ;; (completion-preview-mode t) ;; mode-map conflicts with regular completion
  :bind
  ( :map global-map
    ("M-i" . completion-at-point)))

;; TODO: Better bindings when in org-mode, don't override existing bindings e.g. M-n / M-p
(use-package org ;; org-mode
  :ensure nil
  :hook
  (org-mode . org-mode-setup)
  (org-mode . visual-line-mode)
  (org-agenda-mode . hl-line-mode)
  :bind
  ( :map global-leader-map
    ("n a" . org-agenda)
    ("n L" . org-store-link)
    ("n ," . org-mark-ring-goto)
    ("n <" . org-mark-ring-push)
    ("n s" . consult-org-grep)
    ("n t" . org-todo-list)
    ("n T" . org-cycle-agenda-directories))
  ( :map org-mode-map
    ([remap goto-address-at-point] . org-open-at-point)
    ([remap kill-sentence] . org-cut-subtree)
    ([remap consult-outline] . consult-org-heading)
    ("C-c M-g" . avy-org-refile-as-child)
    ("M-H" . org-babel-mark-block)
    ("M-n" . org-next-visible-heading)
    ("M-p" . org-previous-visible-heading)
    ("C-M-a" . org-up-element)
    ("C-M-e" . org-down-element)
    ("M-N" . org-move-subtree-down)
    ("M-P" . org-move-subtree-up))
  :commands (org-cycle-agenda-directories)
  :custom
  (org-agenda-files '("tasks.org" "journal.org" "notes.org"))
  (org-agenda-span 'week)
  (org-agenda-tags-column -80)
  (org-agenda-tags-todo-honor-ignore-options t)
  (org-agenda-todo-ignore-deadlines 'far)
  (org-agenda-todo-ignore-scheduled 'future)
  (org-agenda-window-setup 'current-window) ;; display buffer setting
  (org-archive-location ".archive::* From %s")
  (org-archive-mark-done t)
  (org-confirm-babel-evaluate nil)
  (org-deadline-warning-days 14)
  (org-directory "~/Documents/notes")
  (org-enforce-todo-dependencies t)
  (org-enforce-todo-checkbox-dependencies nil)
  (org-src-content-indentation 0)
  (org-fold-catch-invisible-edits 'show-and-error)
  (org-hide-block-startup t)
  (org-hide-drawer-startup t)
  (org-hide-emphasis-markers t)
  (org-hide-leading-stars t)
  (org-insert-heading-respect-content nil)
  (org-list-demote-modify-bullet '(("-" . "+") ("+" . "-")))
  (org-log-done 'time)
  (org-log-into-drawer t)
  (org-refile-targets '((nil :maxlevel . 2) (org-agenda-files :maxlevel . 1)))
  (org-special-ctrl-a/e t)
  (org-startup-folded 'content)
  (org-startup-indented t)
  (org-tags-column -80)
  (org-use-fast-todo-selection 'expert)
  (org-agenda-sorting-strategy
   '((agenda habit-down time-up urgency-down category-keep)
     (todo deadline-up habit-up urgency-down category-keep) ;; better to not keep tasks jumping around.
     (search category-keep)))
  :init
  (defun org-mode-setup ()
    (electric-indent-local-mode -1))
  (defun consult-org-grep ()
    "Search org directory."
    (interactive)
    (consult-ripgrep (expand-file-name org-directory user-emacs-directory)))
  (defvar org-agenda-directories '()
    "List of directories to toggle for org-agenda-files.")
  (defun org-cycle-agenda-directories ()
    "Toggle between directories in `org-agenda-directories` for `org-agenda-files`."
    (interactive)
    (require 'org)
    (let* ((current-dir (or org-directory (car org-agenda-directories)))
           (next-dir (or (cadr (member current-dir org-agenda-directories))
                         (car org-agenda-directories)
                         org-directory)))
      (message (format "Cycling org-directory to %s" next-dir))
      (setopt org-directory next-dir)))
  :config
  (org-babel-do-load-languages
   'org-babel-load-languages
   '((shell . t))))

(use-package org-capture
  :ensure nil
  :bind ( :map global-leader-map
          ("n '" . org-capture-goto-last-stored)
          ("n k" . org-capture)
          ("n K" . org-capture-goto-target))
  :commands (org-capture org-capture-goto-target)
  :custom
  ;; https://orgmode.org/manual/Capture-templates.html
  (org-capture-templates
   `(("t" "Task" entry (file+headline "tasks.org" "Task") "* TODO %? \n%U\n" :empty-lines 2)
     ("n" "Note" entry (file+headline "notes.org" "Note") "* %?\n" :empty-lines 2)
     ("j" "Journal" entry (file+olp+datetree "journal.org") "* %?\n%T\n"))))

(use-package org-id
  :ensure nil
  :defer
  :commands (org-insert-heading-link org-heading-backlinks)
  :bind ( :map org-mode-map
          ("C-c l" . org-insert-heading-link)
          ("C-c b" . org-heading-backlinks))
  :init
  (defun org-insert-heading-link ()
    "Select a heading in the current buffer and insert an Org link to it.
With an active region, replace it and use its text as the default description."
    (interactive)
    (let* ((region (and (use-region-p)
                        (cons (copy-marker (region-beginning)) (copy-marker (region-end)))))
           ;; Same UI as `consult-org-heading', but returns the heading marker
           (marker (progn
                     (require 'consult-org)
                     (consult--read (consult-org--headings nil nil nil)
                                    :prompt "Link to heading: "
                                    :category 'org-heading
                                    :sort nil
                                    :require-match t
                                    :narrow (consult-org--narrow)
                                    :state (consult--jump-preview)
                                    :annotate #'consult-org--annotate
                                    :lookup (apply-partially #'consult--lookup-prop 'org-marker))))
           (id (org-with-point-at marker (org-id-get-create)))
           (title (if region
                      (buffer-substring-no-properties (car region) (cdr region))
                    (org-with-point-at marker
                      (substring-no-properties
                       (org-link-display-format (org-get-heading t t t t))))))
           (description (read-string "Description: " title)))
      (when region
        (delete-region (car region) (cdr region))
        (goto-char (car region)))
      (insert (org-link-make-string (concat "id:" id) description))))
  (defun org-heading-backlinks ()
    "Search `org-directory' for links to the current heading's ID."
    (interactive)
    (let ((id (or (org-entry-get nil "ID") (user-error "Heading has no ID"))))
      (consult-ripgrep org-directory (concat "id:" id))))
  :custom
  (org-id-track-globally t)
  (org-id-link-to-org-use-id 'create-if-interactive-and-no-custom-id)
  (org-id-locations-file (expand-cache-path "org-id/locations")))

(use-package paren
  :ensure nil
  :custom
  (show-paren-delay 0)
  (show-paren-style 'parenthesis)
  (show-paren-context-when-offscreen 'overlay)
  :config
  (show-paren-mode))

(use-package proced
  :ensure nil
  :bind
  ( :map global-leader-map
    ("o p" . proced))
  :custom
  (proced-tree-flag t)
  (proced-descend t)
  (proced-filter 'user)
  (proced-auto-update-interval 1)
  (proced-auto-update-flag 'visible)
  (proced-goal-attribute nil)
  (proced-show-remote-processes t)
  (proced-enable-color-flag t)
  (proced-format 'short))

(use-package project
  :ensure nil
  :bind
  ( :map project-prefix-map
    ("SPC" . project-switch-to-buffer)
    ("0" . project-kill-buffers)
    ("R" . project-remember-project)
    ("r" . project-remember-projects-under)
    ("%" . project-query-replace-regexp)
    ("d" . project-dired)
    ("y" . project-copy-directory)
    ("D" . project-find-dir)
    ("U" . project-forget-project)
    ("u" . project-forget-projects-under)
    ("z" . project-forget-zombie-projects))
  :custom
  (project-list-file (expand-cache-path "projects"))
  (project-switch-commands
   '((project-dired "Dir" ?d)
     (project-find-file "File" ?f)
     (project-find-regexp "Regexp" ?g)))
  ;; Excellent for mono repos with multiple langs, makes Eglot happy
  ;; (project-vc-extra-root-markers '("Cargo.toml" "package.json" "go.mod"))
  :init
  (keymap-set global-leader-map "p" project-prefix-map)
  (defun project-add-switch-command (command name &optional key)
    "Add COMMAND with NAME and KEY to `project-switch-commands' and keep sorted.
An existing entry on the same KEY (a character) is replaced."
    (let ((new (if key (list command name key) (list command name))))
      (setq project-switch-commands
            (sort (cons new
                        (seq-remove (lambda (entry) (or (equal entry new) (and key (eql key (nth 2 entry)))))
                                    project-switch-commands))
                  (lambda (a b) (string< (cadr a) (cadr b)))))))
  (defun project-directory ()
    "Current project directory."
    (let ((project (project-current)))
      (and project (project-root project))))
  (defun project-copy-directory ()
    (interactive)
    (copy-value (project-directory)))
  :config
  (require 'vc-git) ;; project-find-file requires vc-git--program-version
  (project-forget-zombie-projects))

(use-package recentf
  :ensure nil
  :defer 2
  :bind
  ( :map search-map
    ("r" . recentf-open))
  :custom
  (recentf-auto-cleanup (if (daemonp) 300 'never))
  (recentf-max-menu-items 15)
  (recentf-max-saved-items 300)
  (recentf-exclude (list "^/\\(?:ssh\\|su\\|sudo\\)?:"))
  (recentf-save-file (expand-cache-path "recentf"))
  :config
  (recentf-mode t))

(use-package register
  :ensure nil
  :bind ( :map goto-map
          ("j" . jump-to-register)
          ("J" . point-to-register))
  :custom
  (register-use-preview 'traditional)
  (register-preview-delay 0.5))

(use-package rmail
  :ensure nil
  :bind ( :map global-leader-map
          ("o m" . rmail))
  :hook (rmail-show-message . goto-address-mode)
  :custom
  (rmail-confirm-expunge nil)
  (rmail-summary-line-count-flag nil)
  (rmail-summary-recipient-function #'rmail-summary-recipient-me)
  :config
  (setopt rmail-summary-address-width 12) ;; loads from rmailsum.el
  (defconst rmail-summary-date-width 13
    "Width of the summary date column; fits \"12/31 12:00pm\".")
  (defun rmail-summary-reformat (summary)
    "Show SUMMARY's date as 3:00am today, 12/8 3:00am this year, else
12/8/2025 3:00am, and left-align its address."
    (let* ((date (mail-fetch-field "date"))
           (time (and date (ignore-errors (date-to-time date))))
           (stamp (if (null time)
                      (substring (car summary) 0 6)
                    (format-time-string
                     (concat (cond ((= (time-to-days time) (time-to-days nil)) "")
                                   ((equal (format-time-string "%Y" time)
                                           (format-time-string "%Y"))
                                    "%-m/%-d ")
                                   (t "%-m/%-d/%Y "))
                             "%-I:%M%#p")
                     time))))
      (cons (concat (string-pad stamp rmail-summary-date-width) "  "
                    (string-pad (string-trim-left (substring (car summary) 8))
                                rmail-summary-address-width))
            (cdr summary))))
  (advice-add 'rmail-header-summary :filter-return #'rmail-summary-reformat)
  (defun rmail-summary-recipient-me (to)
    "Return \"me\" when TO is only my login, else its stripped addresses."
    (let ((addr (rmail-summary-recipient-strip-quoted-names to))
          (pattern (format "\\`%s\\(@[^,]*\\)?\\'" (regexp-quote (user-login-name)))))
      (if (string-match-p pattern addr) "me" addr)))
  (require 'message)                    ; for `message-header-subject'
  (setq rmail-summary-font-lock-keywords
        `(("^ *[0-9]+D.*" . font-lock-string-face) ; deleted
          ("^ *[0-9]+-.*" . font-lock-type-face) ; unread
          (,(format "^ *[0-9]+[^D-] \\(.\\{%d\\}\\)" rmail-summary-date-width) 1 font-lock-keyword-face)
          (,(format "^ *[0-9]+[^D-] .\\{%d\\}  .\\{%d\\}  \\(.*\\)" rmail-summary-date-width rmail-summary-address-width) 1 'message-header-subject)
          ("{ \\([^\n}]+\\) }" 1 font-lock-comment-face))))

(use-package savehist
  :ensure nil
  :custom
  (savehist-save-minibuffer-history t)    ; t is default
  (savehist-additional-variables
   '(kill-ring                            ; clipboard
     register-alist                       ; macros
     mark-ring global-mark-ring           ; marks
     search-ring regexp-search-ring))     ; searches
  (savehist-file (expand-cache-path "history"))
  :config
  (savehist-mode t))

(use-package saveplace
  :ensure nil
  :custom
  (save-place-file (expand-cache-path "saveplace"))
  (save-place-limit 600)
  :config
  (save-place-mode t))

(use-package tramp
  :ensure nil
  :defer
  :custom
  (tramp-copy-size-limit (* 2 1024 1024)) ;; 2MB
  (tramp-use-scp-direct-remote-copying t)
  (tramp-verbose 2)
  :config
  ;; Variable not available until after tramp is loaded.
  (setq tramp-persistency-file-name (expand-cache-path "tramp")))

(use-package transient
  :ensure nil
  :defer
  :custom
  (transient-history-file (expand-cache-path "transient/history.el"))
  (transient-levels-file (expand-cache-path "transient/levels.el"))
  (transient-values-file (expand-cache-path "transient/values.el")))

(use-package tab-bar
  :ensure nil
  :defer
  :init
  (defun tab-bar-tab-name-project ()
    (if (project-current)
        (propertize (format "[%s]" (project-name (project-current))) 'face 'bold)
      (tab-bar-tab-name-current)))
  (defun tab-bar-tab-name-format-hints-current-star (name tab index)
    (cond
     ((not tab-bar-tab-hints) name)
     ((eq (car tab) 'current-tab) (concat "→ " name))
     (t (concat (format "%d " index) name))))
  :bind
  ( :map global-map
    ("s-t" . tab-new)
    ("s-w" . tab-close)
    ("s-{" . tab-previous)
    ("s-}" . tab-next)
    :map tab-prefix-map
    ("SPC" . tab-switch)
    ("RET" . nil)
    ("T" . tab-bar-mode)
    ("'" . tab-recent))
  :custom
  (tab-bar-new-tab-choice "*scratch*")
  (tab-bar-tab-hints t)
  (tab-bar-show 1)
  (tab-bar-select-tab-modifiers '(super))
  (tab-bar-auto-width nil)
  (tab-bar-separator "   ")
  (tab-bar-close-button-show nil)
  (tab-bar-close-button nil)
  (tab-bar-new-button-show nil)
  (tab-bar-new-button nil)
  (tab-bar-tab-name-function 'tab-bar-tab-name-project)
  (tab-bar-tab-name-format-functions '(tab-bar-tab-name-format-hints-current-star
                                       tab-bar-tab-name-format-close-button
                                       tab-bar-tab-name-format-face
                                       tab-bar-tab-name-format-mouse-face))
  (tab-bar-format '(tab-bar-format-tabs-groups
                    tab-bar-separator
                    tab-bar-format-align-right
                    tab-bar-format-global))
  :config
  (tab-bar-history-mode 1)
  (set-face-attribute 'tab-bar-tab nil :weight 'bold)
  (set-face-attribute 'tab-bar-tab-inactive nil :inherit 'tab-bar :foreground "gray50"))

(use-package treesit
  :ensure nil
  :defer
  :custom
  (treesit-font-lock-level 4)
  :init
  (defvar treesit-install-directory (expand-cache-path "treesit/langs")
    "Treesit installation directory of langs.")
  (defun treesit-install-with-cache-dir (orig-fn lang &optional out-dir)
    (funcall orig-fn lang treesit-install-directory))
  :config
  (add-to-list 'treesit-extra-load-path treesit-install-directory)
  (advice-add 'treesit-install-language-grammar :around #'treesit-install-with-cache-dir)
  (setq treesit-language-source-alist
        '((bash "https://github.com/tree-sitter/tree-sitter-bash" "master" "src")
          (c "https://github.com/tree-sitter/tree-sitter-c")
          (css "https://github.com/tree-sitter/tree-sitter-css")
          (dockerfile "https://github.com/camdencheek/tree-sitter-dockerfile" "main" "src")
          (elixir "https://github.com/elixir-lang/tree-sitter-elixir" "main" "src")
          (go "https://github.com/tree-sitter/tree-sitter-go")
          (gomod "https://github.com/camdencheek/tree-sitter-go-mod")
          (heex "https://github.com/phoenixframework/tree-sitter-heex")
          (janet-simple "https://github.com/sogaiu/tree-sitter-janet-simple")
          (javascript "https://github.com/tree-sitter/tree-sitter-javascript" "master" "src")
          (jsdoc "https://github.com/tree-sitter/tree-sitter-jsdoc" "master" "src")
          (json "https://github.com/tree-sitter/tree-sitter-json")
          (make "https://github.com/alemuller/tree-sitter-make")
          (markdown "https://github.com/tree-sitter-grammars/tree-sitter-markdown" "split_parser" "tree-sitter-markdown/src")
          (markdown-inline "https://github.com/tree-sitter-grammars/tree-sitter-markdown" "split_parser" "tree-sitter-markdown-inline/src")
          (python "https://github.com/tree-sitter/tree-sitter-python")
          (ruby "https://github.com/tree-sitter/tree-sitter-ruby" "master" "src")
          (rust "https://github.com/tree-sitter/tree-sitter-rust" "master" "src")
          (toml "https://github.com/ikatyang/tree-sitter-toml" "master" "src")
          (tsx "https://github.com/tree-sitter/tree-sitter-typescript" "master" "tsx/src")
          (typescript "https://github.com/tree-sitter/tree-sitter-typescript" "master" "typescript/src")
          (vue "https://github.com/ikatyang/tree-sitter-vue")
          (yaml "https://github.com/tree-sitter-grammars/tree-sitter-yaml" "master" "src"))))

(use-package uniquify
  :ensure nil
  :defer
  :custom
  (uniquify-buffer-name-style 'forward)
  (uniquify-strip-common-suffix t)
  (uniquify-after-kill-buffer-p t))

(use-package window ;; display-buffer settings
  :ensure nil
  :defer
  :bind ( :map global-map
          ([remap split-window-below] . split-window-below-and-jump)
          ([remap split-window-right] . split-window-right-and-jump)
          ("M-o" . other-window)
          ("M-O" . other-window-prefix)
          :map global-leader-map
          ("0" . delete-window)
          ("1" . delete-other-windows)
          ("2" . split-window-below-and-jump)
          ("3" . split-window-right-and-jump)
          ("=" . balance-windows-area)
          :map window-prefix-map
          ("H" . windmove-swap-states-left)
          ("J" . windmove-swap-states-down)
          ("K" . windmove-swap-states-up)
          ("L" . windmove-swap-states-right)
          ("h" . windmove-left)
          ("j" . windmove-down)
          ("k" . windmove-up)
          ("l" . windmove-right))
  :custom
  (split-width-threshold (* fill-column 2))
  (split-height-threshold 60)
  :init
  (keymap-set goto-map "w" window-prefix-map) ;; best ergonomic binding g-w.
  (defun split-window-below-and-jump ()
    "Split window below and jump to it."
    (interactive)
    (select-window (split-window-below)))
  (defun split-window-right-and-jump ()
    "Split window right and jump to it."
    (interactive)
    (select-window (split-window-right))))

(use-package wdired
  :ensure nil
  :commands (wdired-change-to-wdired-mode)
  :custom
  (wdired-allow-to-change-permissions t)
  (wdired-create-parent-directories t))

(use-package which-func
  :ensure nil
  :custom
  (which-func-update-delay 1.0)
  (which-func-display 'mode-and-header)
  :bind
  ( :map global-leader-map
    ("m f" . which-function-mode)))

(use-package which-key
  :defer 2
  :ensure nil
  :bind
  ( :map help-map
    ("?" . which-key-show-major-mode))
  :custom
  (which-key-side-window-location 'right)
  (which-key-separator " ")
  (which-key-prefix-prefix "… ")
  (which-key-max-display-columns 3)
  (which-key-sort-uppercase-first nil)
  (which-key-idle-delay 1.0)
  (which-key-idle-secondary-delay 0.2)
  (which-key-add-column-padding 1)
  (which-key-max-description-length 40)
  :config
  (which-key-mode))

(use-package whitespace
  :ensure nil
  :hook (before-save . nuke-trailing-whitespace)
  :bind
  ( :map global-leader-map
    ("x w" . whitespace-cleanup))
  :init
  (defun nuke-trailing-whitespace ()
    ;; Running delete-trailing-whitespace on certain special modes can cause issues.
    ;; So only run in prog-mode.
    (when (derived-mode-p 'prog-mode)
      (delete-trailing-whitespace))))

(use-package xref
  :ensure nil
  :defer
  :custom
  (xref-after-return-hook '(recenter xref-pulse-momentarily))
  :config
  (when (executable-find "rg")
    (setopt xref-search-program 'ripgrep)))

(provide 'emacs-builtins)
;;; emacs-builtins.el ends here
