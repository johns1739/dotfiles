;;; minimal-init.el --- Minimal builtins-only terminal init -*- lexical-binding: t; -*-

;; Self-contained: copy to a machine as ~/.emacs.d/init.el (or run `emacs -nw -q -l minimal-init.el').
;; Built-in packages only. Requires Emacs 30+.

(setq custom-file (locate-user-emacs-file "minimal-custom.el"))

;;; Settings

(setopt inhibit-startup-message t
        warning-minimum-level :error
        visible-bell nil
        ring-bell-function 'ignore
        use-short-answers t
        confirm-kill-emacs 'y-or-n-p
        fill-column 100
        tab-width 4
        indent-tabs-mode nil
        require-final-newline t
        vc-follow-symlinks t
        scroll-conservatively most-positive-fixnum
        scroll-margin 1
        scroll-preserve-screen-position t
        history-length 1000
        history-delete-duplicates t
        kill-do-not-save-duplicates t
        set-mark-command-repeat-pop t
        read-extended-command-predicate #'command-completion-default-include-p)

;; Completion
(setopt completion-styles '(basic partial-completion substring)
        tab-always-indent 'complete
        completion-ignore-case t
        read-buffer-completion-ignore-case t
        read-file-name-completion-ignore-case t
        completion-auto-help 'always
        completion-auto-select 'second-tab
        completion-show-help nil
        completions-format 'one-column
        completions-detailed t)

;; Backups and auto-saves
(setopt create-lockfiles nil
        backup-by-copying t
        version-control t
        delete-old-versions t
        kept-new-versions 10
        kept-old-versions 0
        backup-directory-alist `(("." . ,(locate-user-emacs-file "backups/")))
        auto-save-file-name-transforms `((".*" ,temporary-file-directory t)))

;; Packages
(setopt isearch-lazy-count t
        isearch-allow-scroll t
        dired-dwim-target t
        dired-kill-when-opening-new-dired-buffer t
        uniquify-buffer-name-style 'forward
        show-paren-delay 0
        ibuffer-expert t
        xterm-extra-capabilities '(setSelection getSelection)
        recentf-max-saved-items 300)

;; Hippie expand
(with-eval-after-load 'hippie-expand
  (setopt hippie-expand-try-functions-list
          '(try-expand-list
            try-expand-line
            try-expand-line-all-buffers
            try-expand-dabbrev-visible
            try-expand-dabbrev
            try-expand-dabbrev-all-buffers
            try-complete-file-name
            try-complete-file-name-partially)))

;;; Modes

(column-number-mode 1)
(delete-selection-mode 1)
(global-auto-revert-mode 1)
(global-completion-preview-mode 1)
(global-display-line-numbers-mode 1)
(global-so-long-mode 1)
(menu-bar-mode -1)
(recentf-mode 1)
(save-place-mode 1)
(savehist-mode 1)
(which-key-mode 1)
(xterm-mouse-mode 1)

;;; Keys

(defun open-custom-file ()
  "Visit `custom-file'."
  (interactive)
  (find-file custom-file))

(keymap-global-set "M-j" #'join-line)
(keymap-global-set "M-J" #'duplicate-line)
(keymap-global-set "M-n" #'forward-paragraph)
(keymap-global-set "M-p" #'backward-paragraph)
(keymap-global-set "M-o" #'other-window)
(keymap-global-set "M-i" #'completion-at-point)
(keymap-global-set "M-I" #'hippie-expand)
(keymap-global-set "<remap> <list-buffers>" #'ibuffer)
(keymap-global-set "M-?" #'help-command)

(keymap-global-set "C-x SPC" goto-map)
(keymap-set goto-map "SPC" #'switch-to-buffer)
(keymap-set goto-map ";" #'scratch-buffer)
(keymap-set goto-map "," #'open-custom-file)

(keymap-set goto-map "s" search-map)
(keymap-set search-map "r" #'recentf-open)

(keymap-set prog-mode-map "<remap> <kill-sentence>" #'kill-sexp)
(keymap-set prog-mode-map "<remap> <backward-sentence>" #'backward-sexp)
(keymap-set prog-mode-map "<remap> <forward-sentence>" #'forward-sexp)

;; Custom Example
;; (load-theme 'wombat :no-confirm)
;; (set-face-background 'default "unspecified-bg")
(load custom-file :no-error-if-file-missing)

(provide 'minimal-init)
;;; minimal-init.el ends here
