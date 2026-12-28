;;; emacs-packages.el --- Third Party Packages  -*- lexical-binding: t; -*-

(use-package ace-window
  ;; After calling ace-window, press ? for more actions
  :bind (([remap other-window] . ace-window))
  :custom
  (aw-scope (if (daemonp) 'frame 'visible))
  (aw-dispatch-when-more-than 2)
  :config
  (setq aw-dispatch-alist ;; defvar, not a defcustom
        '((?k aw-delete-window "Delete Window")
          (?m aw-swap-window "Swap Windows")
          (?M aw-move-window "Move Window")
          (?c aw-copy-window "Copy Window")
          (?o aw-flip-window)
          (?b aw-switch-buffer-other-window "Switch Buffer Other Window")
          (?K delete-other-windows "Delete Other Windows")
          (?T aw-transpose-frame "Transpose Frame")
          (?? aw-show-dispatch-help))))

(use-package avy
  :bind (([remap goto-line] . avy-goto-line)
         :map quick-edit-map
         ("p" . avy-copy-line)
         ("P" . avy-copy-region)
         ("g" . avy-move-line) ;; g for grab
         ("G" . avy-move-region) ;; G for Grab
         ("k" . avy-kill-whole-line)
         ("K" . avy-kill-region)
         ("y" . avy-kill-ring-save-whole-line)
         ("Y" . avy-kill-ring-save-region)
         :map isearch-mode-map
         ("M-g" . avy-isearch)
         :map goto-map
         ("G" . avy-resume)
         ("g" . avy-goto-char-2)))

(use-package beacon
  :custom
  (beacon-blink-delay 0.4)
  (beacon-blink-duration 0.4)
  (beacon-blink-when-focused t)
  (beacon-color 0.4)
  (beacon-size 60)
  :config
  (beacon-mode 1))

(use-package bufferlo
  ;; Notes: ibuffer, "/ p" removes "local buffers filter", "/ L" turns on the orphan filter.
  ;;        Global list with prefix
  :demand
  :bind ( :map global-map
          ([remap tab-bar-close-tab] . bufferlo-tab-close-kill-buffers)
          ([remap ibuffer] . bufferlo-ibuffer)
          :map global-leader-map
          ("SPC" . bufferlo-switch-to-buffer)
          ("C-SPC" . bufferlo-find-buffer-switch)
          :map project-prefix-map
          ("1" . bufferlo-isolate-project))
  :custom
  (bufferlo-mode-line nil)
  (bufferlo-kill-modified-buffers-policy 'retain-modified-kill-without-file-name)
  (bufferlo-bookmark-frame-save-on-delete 'if-current)
  (bufferlo-bookmark-tab-save-on-close 'if-current)
  (bufferlo-bookmarks-save-at-emacs-exit 'all)
  (bufferlo-bookmarks-auto-save-interval 120)
  (tab-bar-new-tab-choice #'bufferlo-create-local-scratch-buffer)
  :config
  (with-eval-after-load 'consult
    (setq consult-buffer-list-function #'bufferlo-local-buffers))
  (bufferlo-mode 1))

(use-package cape ;; Cape provides Completion At Point Extensions
  :init
  ;; note: Excluded buggy #'cape-line
  (dolist (fn '(cape-elisp-block cape-file cape-dict cape-keyword cape-dabbrev))
    (add-hook 'completion-at-point-functions fn)))

(use-package claude-code-ide
  :if (executable-find "claude")
  :vc (:url "https://github.com/manzaltu/claude-code-ide.el" :rev :newest)
  :bind ( :map global-leader-map
          ("i a" . claude-code-ide-menu)) ;; a for anthropic
  :commands (claude-code-ide-dwim claude-code-ide-dwim-global)
  :init
  (with-eval-after-load 'project
    (project-add-switch-command #'claude-code-ide-dwim "Claude" ?a))
  (with-eval-after-load 'claude-code-ide-transient
    (transient-insert-suffix 'claude-code-ide-menu "s"
      '("SPC" "Switch to Session" claude-code-ide-list-sessions))
    (transient-insert-suffix 'claude-code-ide-menu "s"
      '("RET" "Start/switch to Session" claude-code-ide-dwim))
    (transient-insert-suffix 'claude-code-ide-menu "s"
      '("g" "Start/switch to Global Session" claude-code-ide-dwim-global)))
  (defun claude-code-ide-dwim ()
    "Start or switch to a Claude Code IDE session."
    (interactive)
    (condition-case nil
        (claude-code-ide-switch-to-buffer)
      (user-error (claude-code-ide))))
  (defcustom claude-code-ide-global-directory "~/"
    "Directory used by `claude-code-ide-dwim-global' for its session."
    :type 'directory
    :group 'claude-code-ide)
  (defun claude-code-ide-dwim-global ()
    "Start or switch to a Claude Code IDE session not tied to a project."
    (interactive)
    (let ((default-directory (file-name-as-directory (expand-file-name claude-code-ide-global-directory)))
          (project-find-functions nil))
      (claude-code-ide-dwim)))
  :custom
  (claude-code-ide-no-flicker t)
  (claude-code-ide-use-side-window nil)
  (claude-code-ide-terminal-backend 'ghostel)
  (claude-code-ide-window-side 'left)
  (claude-code-ide-vterm-render-delay 0.01) ; increase for smoother but less responsive
  (claude-code-ide-terminal-initialization-delay 0.2) ; better rendering
  :config
  (claude-code-ide-emacs-tools-setup))

(use-package consult
  :bind
  (([remap bookmark-jump]                 . consult-bookmark)
   ([remap imenu]                         . consult-imenu)
   ([remap isearch-edit-string]           . consult-isearch-history)
   ([remap jump-to-register]              . consult-register-load)
   ([remap load-theme]                    . consult-theme)
   ([remap point-to-register]             . consult-register-store)
   ([remap project-switch-to-buffer]      . consult-project-buffer)
   ([remap recentf-open]                  . consult-recent-file)
   ([remap recentf]                       . consult-recent-file)
   ([remap switch-to-buffer-other-frame]  . consult-buffer-other-frame)
   ([remap switch-to-buffer-other-tab]    . consult-buffer-other-tab)
   ([remap switch-to-buffer-other-window] . consult-buffer-other-window)
   ([remap switch-to-buffer]              . consult-buffer)
   ([remap yank-from-kill-ring]           . consult-yank-from-kill-ring)
   ([remap yank-pop]                      . consult-yank-pop))
  ( :map global-leader-map
    ("d SPC"                              . consult-flymake)
    ("n SPC"                              . consult-org-agenda)
    ;; Emacs settings
    (", SPC"                              . consult-emacs-packages)
    (", m"                                . consult-minor-mode-menu)
    (", s"                                . consult-emacs-search)
    ;; Text Edits
    ("x \\"                               . align)
    ("x |"                                . align-current)
    ("x )"                                . consult-kmacro)
    ("x k"                                . consult-keep-lines)
    ("x f"                                . flush-lines)
    ("x s"                                . sort-lines)
    ("x S"                                . reverse-region)
    ("x u"                                . delete-duplicate-lines))
  ( :map minibuffer-mode-map
    ("C-r"                                . consult-history))
  ( :map search-map
    ("f"                                  . consult-find)
    ("s"                                  . consult-ripgrep)
    ("g"                                  . consult-grep)
    ("G"                                  . consult-git-grep)
    ("k"                                  . consult-focus-lines))
  ( :map goto-map
    ("r" . consult-grep-match)
    ("e" . consult-compile-error)
    ("I" . consult-imenu-multi)
    ("l" . consult-line)
    ("L" . consult-line-multi)
    ("o" . consult-outline)
    ("M-m" . consult-mark)
    ("M-M" . consult-global-mark))
  ( :map help-map
    ("SPC" . consult-info))
  :init
  (defun consult-emacs-search (&optional initial)
    "Search emacs configurations."
    (interactive)
    (consult-grep (list (file-name-directory (file-truename user-init-file)) custom-file) initial))
  (defun consult-emacs-packages ()
    "Search emacs package configurations."
    (interactive)
    (consult-emacs-search "^(use-package\\ "))
  :hook
  (completion-list-mode . consult-preview-at-point-mode)
  :custom
  (completion-in-region-function #'consult-completion-in-region)
  (register-preview-function #'consult-register-format)
  (xref-show-xrefs-function #'consult-xref)
  (xref-show-definitions-function #'consult-xref)
  :config
  (with-eval-after-load 'project
    (project-add-switch-command 'consult-project-buffer "Buffer" ?\s)
    (project-add-switch-command 'consult-ripgrep "Search" ?s))
  (if (executable-find "fd") ;; faster version
      (bind-keys :map search-map
                 ("f" . consult-fd))))

(use-package corfu
  :defer 2
  :bind ( :map corfu-map
          ("TAB" . corfu-complete)
          ("RET" . nil))
  :custom
  (corfu-auto nil)
  (corfu-auto-delay 0.2)
  (corfu-auto-prefix 2)
  (corfu-cycle t)
  (corfu-echo-delay 0.2)
  (corfu-min-width 20)
  (corfu-popupinfo-delay '(0.6 . 0.2))
  (corfu-preselect 'prompt)
  (corfu-preview-current 'prompt)
  (corfu-quit-at-boundary 'separator)
  (corfu-quit-no-match 'separator)
  (corfu-separator ?\s)
  :config
  (global-corfu-mode 1)
  (corfu-popupinfo-mode 1)
  (corfu-history-mode 1)
  (add-to-list 'savehist-additional-variables 'corfu-history))

(use-package dashboard
  :demand
  :if (daemonp) ;; Better when used w/ emacs server.
  :custom
  (initial-buffer-choice 'dashboard-open)
  (dashboard-center-content t)
  (dashboard-vertically-center-content t)
  :config
  (dashboard-setup-startup-hook))

(use-package deadgrep
  :bind ( :map global-map
          ([remap project-find-regexp] . deadgrep)
          :map search-map
          ("g" . deadgrep)
          :map deadgrep-mode-map
          ("C-w" . deadgrep-edit-mode)))

(use-package denote ;; used to create references to org notes
  :hook (dired-mode . denote-dired-mode) ;; Apply colours to Denote names in dired.
  :bind ( :map global-leader-map
          ("n d SPC" . denote-open-or-create)
          ("n d n" . denote)
          ("n d r" . denote-rename-file)
          ("n d R" . denote-rename-file-using-front-matter)
          ("n d l" . denote-link)
          ("n d b" . denote-backlinks)
          ("n d d" . denote-dired)
          ("n d g" . denote-grep))
  :custom
  (denote-directory (expand-file-name "denote/" org-directory))
  (denote-date-prompt-use-org-read-date t)
  (denote-save-buffers t)
  (denote-sort-dired-extra-prompts nil)
  :init
  (with-eval-after-load 'org-capture
    (add-to-list 'org-capture-templates
                 '("d" "Denote" plain
                   (file denote-last-path)
                   #'denote-org-capture
                   :kill-buffer t)))
  (with-eval-after-load 'org
    (bind-keys :map org-mode-map
               ("C-c n l" . denote-link-or-create)
               ("C-c n /" . denote-find-link)
               ("C-c n ?" . denote-find-backlink)
               ("C-c n r" . denote-rename-file)
               ("C-c n R" . denote-change-file-type-and-front-matter)))
  (with-eval-after-load 'dired-mode
    (bind-keys :map dired-mode-map
               ("C-c C-n i" . denote-dired-link-marked-notes)
               ("C-c C-n r" . denote-dired-rename-files)
               ("C-c C-n k" . denote-dired-rename-marked-files-with-keywords)
               ("C-c C-n R" . denote-dired-rename-marked-files-using-front-matter)))
  :config
  ;; nicer file name in mode-line
  (denote-rename-buffer-mode t))

(use-package diff-hl ;; git diff changes in fringe
  :after magit
  :commands (diff-hl-show-hunk)
  :init
  (with-eval-after-load 'magit
    (transient-append-suffix 'magit-file-dispatch "d"
      '("H" "Diff Hunks" diff-hl-show-hunk))
    (transient-append-suffix 'magit-file-dispatch "d"
      '("h" "Diff Markers" diff-hl-mode)))
  :hook
  (magit-post-refresh . diff-hl-magit-post-refresh)
  :custom
  (diff-hl-draw-borders t)
  :config
  ;; meow's own shim advises `diff-hl-show-hunk-inline-popup', an obsolete
  ;; alias since diff-hl 0.11.0, so motion state is never entered. The
  ;; switch back to normal on `diff-hl-show-hunk-hide' still works.
  (with-eval-after-load 'meow
    (advice-add 'diff-hl-show-hunk-inline :before #'meow--switch-to-motion)))

(use-package docker
  :if (executable-find "docker")
  :bind ( :map global-leader-map
          ("o k" . docker))
  :custom
  ;; Status is required: docker.el uses it for row faces and counts
  (docker-container-columns
   '((:name "Image" :width 15 :template "{{ json .Image }}" :sort nil :format nil)
     (:name "Created" :width 23 :template "{{ json .CreatedAt }}" :sort nil
            :format (lambda (x) (format-time-string "%F %T" (date-to-time x))))
     (:name "Status" :width 20 :template "{{ json .Status }}" :sort nil :format nil)
     (:name "Ports" :width 10 :template "{{ json .Ports }}" :sort nil :format nil)
     (:name "Names" :width 10 :template "{{ json .Names }}" :sort nil :format nil))))

(use-package dumb-jump
  :commands (dumb-jump-xref-activate)
  :custom
  (dumb-jump-prefer-searcher 'rg)
  :init
  ;; (setopt dumb-jump-debug t)
  (add-hook 'xref-backend-functions #'dumb-jump-xref-activate))

;; color-schemes
(use-package ef-themes :defer)
(use-package modus-themes :defer)
(use-package standard-themes :defer)
(use-package doric-themes :defer)

(use-package elfeed
  :commands (elfeed)
  :bind ( :map global-leader-map
          ("o n" . elfeed)) ;; news
  :custom
  (elfeed-db-directory (expand-cache-path "elfeed"))
  (elfeed-feeds
   '(("http://nullprogram.com/feed/" null emacs)
     ("https://planet.emacslife.com/atom.xml" emacslife emacs)
     ("https://modern-sql.com/feed" modernsql sql)
     ;; ("https://www.reddit.com/r/ExperiencedDevs/top/.rss?t=month" reddit news)
     ;; ("https://hnrss.org/frontpage" hn news)
     ;; ("https://hnrss.org/jobs" hn jobs)
     ("https://lobste.rs/rss" lobste news))))

(use-package envrc
  ;; Must activate at the end
  :hook (after-init . envrc-global-mode))

(use-package find-file-in-project ;; project-aware ffip
  ;; https://github.com/redguardtoo/find-file-in-project
  :bind
  ( :map goto-map
    ("u" . find-file-in-project-at-point)
    ("U" . find-file-in-project-by-selected))
  :config
  (if (executable-find "fd")
      (setopt ffip-use-rust-fd t)))

(use-package forge
  ;; https://docs.magit.vc/forge/
  ;; setup:
  ;; Create ~/.authinfo with content:
  ;; machine api.github.com login USERNAME^forge password TOKEN
  ;; where USERNAME: git config --global github.user jubajr17
  ;; and TOKEN: from https://github.com/settings/tokens
  ;;            in a browser to generate a new "classic" token using
  ;;            the repo, user and read:org scopes
  ;; Run M-x auth-source-forget-all-cached (auth-source-forget-all-cached)
  :after magit
  :commands (forge-dispatch)
  :custom
  (forge-database-file (expand-cache-path "forge/forge-database.sqlite")))

(use-package format-all
  ;; https://github.com/lassik/emacs-format-all-the-code#supported-languages
  :commands (format-all-mode format-all-region-or-buffer)
  :bind ( :map global-leader-map
          ("TAB" . format-all-region-or-buffer)
          ("m TAB" . format-all-mode))
  :custom
  (format-all-show-errors 'errors))

(use-package ghostel
  ;; NOTE: completion/hippie expansion doesn't work well.
  :vc (:url "https://github.com/dakra/ghostel" :lisp-dir "lisp" :rev :newest)
  :bind ( ([remap eshell] . ghostel)
          ([remap project-eshell] . ghostel-project)
          :map ghostel-semi-char-mode-map
          ("M-o" . other-window)
          ("M-'" . meow-last-buffer)
          ("M-q" . meow-quit))
  :hook
  (after-init . ghostel-compile-global-mode)
  (after-init . ghostel-comint-global-mode)
  (ghostel-mode . meow-mode-off)
  :init
  (with-eval-after-load 'project
    (project-add-switch-command #'ghostel-project "Ghostel" ?e)))

(use-package git-link
  :commands (git-link git-link-dispatch)
  :init
  (with-eval-after-load 'magit
    (transient-append-suffix 'magit-file-dispatch
      "e" '("y" "Copy Link" git-link))
    (transient-append-suffix 'magit-file-dispatch
      "y" '("Y" "Copy Link Dispatch" git-link-dispatch))))

(use-package git-timemachine
  :after magit
  :commands (git-timemachine git-timemachine-toggle)
  :hook (git-timemachine-mode . git-timemachine-toggle-meow-state)
  :init
  (transient-append-suffix 'magit-file-dispatch
    "d" '("T" "Timemachine" git-timemachine))
  (defun git-timemachine-refontify (&rest _)
    "Re-fontify buffer after timemachine revision change."
    (font-lock-ensure))
  (defun git-timemachine-toggle-meow-state ()
    "Set meow to motion state when entering timemachine."
    (if git-timemachine-mode
        (progn
          (meow-motion-mode 1)
          (git-timemachine-refontify))
      (meow-normal-mode 1)))
  :config
  (advice-add 'git-timemachine-show-revision :after #'git-timemachine-refontify))

(use-package golden-ratio ;; auto-scales focused buffer
  :bind
  ( :map global-leader-map
    ("m G" . golden-ratio-mode))
  :custom
  (golden-ratio-max-width (* fill-column 1.5))
  :config
  (dolist (command '(gptel-aibo ace-window))
    (add-to-list 'golden-ratio-extra-commands command)))

(use-package gptel ;; ai llm copilot chatgpt
  :custom
  (gptel-default-mode 'org-mode)
  (gptel-prompt-prefix-alist '((markdown-ts-mode . "### ") (org-mode . "* PROMPT ")))
  (gptel-response-prefix-alist '((org-mode . "** RESPONSE\n")))
  (gptel-gh-token-file (expand-cache-path "gptel/copilot-chat/token"))
  (gptel-gh-github-token-file (expand-cache-path "gptel/copilot-chat/github-token"))
  (gptel-crowdsourced-prompts-file (expand-cache-path "gptel/crowdsourced-prompts.csv"))
  :bind
  ( :map global-leader-map
    ("i g SPC" . gptel)
    ("i g :" . gptel-menu)
    ("i g A" . gptel-add)
    ("i g K" . gptel-context-remove-all)
    ("i g R" . gptel-rewrite))
  ( :map gptel-mode-map
    ("C-c C-<return>" . gptel-send)
    ("C-c C-c" . gptel-abort)
    ("C-c C-t" . gptel-org-set-topic)
    ("C-c C-p" . gptel-org-set-properties))
  :hook
  (gptel-mode . visual-line-mode)
  (gptel-mode . gptel-highlight-mode))

(use-package gptel-aibo
  :bind
  ( :map global-leader-map
    ("i g g" . gptel-aibo)
    ("i g I" . gptel-aibo-complete-at-point))
  ( :map gptel-aibo-mode-map
    ("C-c C-<return>" . gptel-aibo-send))
  :config
  (require 'gptel))

(use-package gptel-magit ;; auto-generate commit messages
  :after magit
  :hook (magit-mode . gptel-magit-install)
  :config
  (require 'gptel))

(use-package gptel-quick ;; quick summary of things
  :vc (:url "https://github.com/karthink/gptel-quick" :rev :newest)
  :custom
  (gptel-quick-display 'echo)
  (gptel-quick-use-context t)
  (gptel-quick-timeout 12)
  :bind ( :map global-leader-map
          ("i g ." . gptel-quick))
  :config
  (require 'gptel))

(use-package mixed-pitch ;; prose in variable-pitch, code/tables in fixed-pitch
  :hook ((org-mode markdown-mode Info-mode) . mixed-pitch-mode))

(use-package helpful
  :bind (([remap describe-function] . helpful-callable)
         ([remap describe-command] . helpful-command)
         ([remap describe-variable] . helpful-variable)
         ([remap describe-symbol] . helpful-symbol)
         ([remap describe-key] . helpful-key)
         :map help-map
         ("k" . helpful-key) ;; overshadowed by meow
         ("." . helpful-at-point)
         ("F" . helpful-function))
  :config
  (add-to-list 'display-buffer-alist
               '((major-mode . helpful-mode)
                 (display-buffer-reuse-mode-window))))

(use-package indent-bars
  :bind
  ( :map global-leader-map
    ("m g" . indent-bars-mode)))

(use-package inheritenv ;; Make Emacs temp buffers inherit buffer-local environment variables
  :defer
  :vc (:url "https://github.com/purcell/inheritenv" :rev :newest))

(use-package jinx
  :if (executable-find "enchant-2")
  :bind ( ("C-M-$" . jinx-languages)
          ([remap flyspell-mode] . jinx-mode)
          ([remap ispell-word] . jinx-correct))
  :custom
  (jinx-delay 0.5))

(use-package keychain-environment
  :disabled
  :if (eq system-type 'darwin) ;; macos
  :config
  (keychain-refresh-environment))

(use-package kubernetes
  :if (executable-find "kubectl")
  :bind ( :map global-leader-map
          ("o K" . kubernetes-overview))
  :custom
  (kubernetes-poll-frequency 3600)
  (kubernetes-redraw-frequency 3600))

(use-package magit
  :commands (magit-project-status)
  :bind ( :map global-leader-map
          ("j" . magit-file-dispatch)
          ("J" . magit-dispatch)
          :map magit-status-mode-map
          ("M-k" . magit-copy-diff-as-kill)
          ("C-o" . magit-diff-visit-file-other-window))
  :init
  (with-eval-after-load 'project
    (project-add-switch-command 'magit-project-status "Magit" ?j))
  :custom
  (magit-blame-echo-style 'headings)
  (magit-bury-buffer-function 'magit-restore-window-configuration)
  (magit-list-refs-sortby "-creatordate")
  (magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1)
  :config
  (defun magit-diff-main-branch ()
    (interactive)
    (pcase-let ((`(,arguments ,files) (magit-diff-arguments))
                (file (magit-file-relative-name)))
      (magit-diff-range (concat "origin/" (magit-main-branch) "...HEAD")
                        arguments
                        (or files (and file (list file))))))
  (transient-append-suffix 'magit-diff "r"
    '("m" "Diff origin/main...HEAD" magit-diff-main-branch)))

(use-package marginalia
  :demand
  :custom
  (completions-detailed nil)
  :config
  (marginalia-mode))

(use-package mcp-server
  ;; claude mcp add emacs --scope user -- socat - UNIX-CONNECT:$HOME/.config/emacs/cache/mcp-server/sockets/emacs-mcp-server.sock
  :if (and (daemonp) (executable-find "socat") (executable-find "claude"))
  :vc (:url "https://github.com/rhblind/emacs-mcp-server" :branch "main")
  :hook (emacs-startup . mcp-server-start-unix)
  :custom
  (mcp-server-socket-directory (expand-cache-path "mcp-server/sockets/")))

(use-package meow
  :demand
  :bind
  ( :map global-map
    ("M-q" . meow-quit)
    ("M-'" . meow-last-buffer))
  :custom
  (meow-use-clipboard t)
  (meow-select-on-append t)
  (meow-expand-hint-remove-delay 2)
  (meow-cursor-type-motion '(hbar . 2))
  (meow-goto-line-function #'avy-goto-line)
  :hook
  (ghostel-exit-functions . meow-close-buffer)
  :init
  (defun meow-close-buffer ()
    (meow-quit))
  (defun meow-mode-off ()
    (meow-mode -1))
  (defun meow-save-buffer ()
    "Save buffer and switch to normal mode."
    (interactive)
    (save-buffer)
    (meow-insert-exit))
  (defun meow-search-reverse ()
    (interactive)
    (unless (meow--direction-backward-p)
      (meow-reverse))
    (call-interactively #'meow-search))
  (defun meow-setup ()
    (set-face-attribute 'meow-insert-indicator nil :inherit '(bold-italic warning))
    (set-face-attribute 'meow-beacon-indicator nil :inherit '(bold success))
    (set-face-attribute 'meow-motion-indicator nil :inherit 'italic)
    (dolist (mode '(help-mode csv-mode vterm-mode ghostel-mode sql-interactive-mode))
      (add-to-list 'meow-expand-exclude-mode-list mode))
    (meow-motion-define-key
     (cons "SPC" global-leader-map)
     '("<escape>" . ignore))
    (setq meow-paren-keymap (make-keymap))
    (meow-define-state paren
      "meow state for structural sexp editing"
      :lighter " [P]"
      :keymap meow-paren-keymap)
    (setq meow-cursor-type-paren 'hollow)
    (meow-define-keys 'paren
      '("<escape>" . meow-normal-mode)
      '("l" . forward-sexp)
      '("h" . backward-sexp)
      '("j" . down-list)
      '("k" . backward-up-list)
      '("n" . forward-list)
      '("p" . backward-list)
      '("a" . beginning-of-defun)
      '("e" . end-of-defun)
      '("m" . mark-sexp)
      '("d" . kill-sexp)
      '("D" . backward-kill-sexp)
      '("=" . prog-indent-sexp)
      '("r" . raise-sexp)
      '("s" . delete-pair)
      '("t" . transpose-sexps)
      '("w" . insert-parentheses)
      '("u" . meow-undo)
      '(")" . meow-forward-slurp)
      '("(" . meow-backward-slurp)
      '(">" . meow-forward-barf)
      '("<" . meow-backward-barf)
      '("[" . meow-wrap-square)
      '("{" . insert-pair)
      '("\"" . meow-wrap-string)
      '("S" . meow-split-sexp)
      '("J" . meow-join-sexp))
    (bind-keys :map global-map ([remap save-buffer] . meow-save-buffer))
    (meow-normal-define-key
     (cons "SPC" global-leader-map)
     '("M-DEL" . meow-backward-kill-word)
     '("=" . meow-indent)
     '("0" . meow-expand-0)
     '("9" . meow-expand-9)
     '("8" . meow-expand-8)
     '("7" . meow-expand-7)
     '("6" . meow-expand-6)
     '("5" . meow-expand-5)
     '("4" . meow-expand-4)
     '("3" . meow-expand-3)
     '("2" . meow-expand-2)
     '("1" . meow-expand-1)
     '("%" . meow-query-replace)
     '("M-%" . meow-query-replace-regexp)
     '("-" . negative-argument)
     '("_" . meow-reverse)
     '("(" . nil)
     '(")" . nil)
     '("a" . meow-append)
     '("A" . meow-open-below)
     '("b" . meow-back-word)
     '("B" . meow-back-symbol)
     '("c" . meow-change)
     '("C" . meow-change-save)
     '("d" . meow-delete)
     '("D" . meow-kill)
     '("M-d" . meow-kill-word)
     '("e" . meow-next-word)
     '("E" . meow-next-symbol)
     '("f" . meow-till)
     '("F" . meow-find)
     (cons "g" goto-map)
     '("G" . meow-grab)
     '("h" . meow-left)
     '("H" . meow-back-to-indentation)
     '("i" . meow-insert)
     '("I" . meow-open-above)
     '("j" . meow-next)
     '("J" . meow-join)
     '("k" . meow-prev)
     '("K" . meow-kmacro-lines)
     '("M-k" . meow-kill-symbol)
     '("M-K" . meow-kill-append)
     '("l" . meow-right)
     '("L" . move-end-of-line)
     '("m" . meow-pop-to-mark)
     '("M" . meow-unpop-to-mark)
     '("n" . meow-search)
     '("N" . meow-search-reverse)
     '("o" . meow-block)
     '("O" . meow-to-block)
     '("p" . meow-yank)
     '("P" . meow-yank-pop)
     '("q" . nil) ;; Keep q unbound for other apps to bind.
     '("Q" . meow-quit)
     '("r" . meow-replace)
     '("R" . meow-replace-save)
     '("M-r" . meow-replace-pop)
     (cons "s" search-map)
     '("S" . meow-sync-grab)
     '("t" . meow-pop-grab)
     '("T" . meow-swap-grab)
     '("u" . meow-undo)
     '("U" . meow-undo-in-selection)
     '("v" . meow-page-down)
     '("V" . meow-page-up)
     '("w" . meow-mark-word)
     '("W" . meow-mark-symbol)
     '("x" . meow-line)
     '("X" . meow-kill-whole-line)
     '("y" . meow-save)
     '("Y" . meow-save-append)
     '("z" . meow-pop-selection)
     '("Z" . meow-pop-all-selection)
     '("'" . meow-last-buffer)
     '(";" . meow-comment)
     '(":" . meow-goto-line)
     '("[" . nil)
     '("]" . nil)
     '("/" . meow-visit)
     '("," . meow-inner-of-thing)
     '("<" . meow-beginning-of-thing)
     '("." . meow-bounds-of-thing)
     '(">" . meow-end-of-thing)
     '("<escape>" . meow-cancel-selection)
     '("<backspace>" . meow-backspace)))
  :config
  (meow-setup)
  (meow-setup-indicator)
  (meow-global-mode))

(use-package meow-tree-sitter
  :after meow
  :commands (meow-tree-sitter-node)
  :init
  (meow-normal-define-key
   '("o" . meow-tree-sitter-node))
  :config
  (meow-tree-sitter-register-defaults))

(use-package orderless
  :custom
  (completion-category-overrides '((file (styles partial-completion))))
  (completion-pcm-leading-wildcard t)
  (completion-styles '(orderless basic)))

(use-package org-remark
  :bind ( :map global-map
          ("C-c n m" . org-remark-mark)
          :map global-leader-map
          ("n m" . org-remark-mark)
          ("n M" . org-remark-global-tracking-mode)
          :map org-remark-mode-map
          ("C-c n o" . org-remark-open)
          ("C-c n ]" . org-remark-view-next)
          ("C-c n [" . org-remark-view-prev)
          ("C-c n r" . org-remark-remove)))

(use-package pinentry ;; allows for secure entry of passphrases requested by GnuPG
  :after magit
  :config
  (pinentry-start))

(use-package spacious-padding
  :bind ( :map global-leader-map
          ("m P" . spacious-padding-mode)))

(use-package vertico
  :demand
  :config
  (vertico-mode))

(use-package vertico-posframe
  :after vertico
  :bind ( :map global-leader-map
          ("m V" . vertico-posframe-mode))
  :custom
  (vertico-posframe-poshandler #'posframe-poshandler-frame-center)
  (vertico-posframe-min-width fill-column))

(use-package visual-replace
  :bind ( ([remap query-replace] . visual-replace)
          ([remap query-replace-regexp] . visual-replace-regexp)
          ([remap replace-string] . visual-replace)
          ([remap isearch-query-replace] . visual-replace-from-isearch)
          ([remap isearch-query-replace-regexp] . visual-replace-from-isearch)
          :map search-map
          ("%" . visual-replace-selected))
  :custom
  (visual-replace-display-total t)
  (visual-replace-default-to-full-scope t)
  (visual-replace-keep-initial-position t))

(use-package vundo
  :bind ( ("C-x u" . vundo))
  :hook
  (vundo-pre-enter . meow-mode-off)
  (vundo-post-exit . meow-mode))

(use-package web-server ;; GNU ELPA build lacks `ws-process' needed by claude-code-ide
  :vc (:url "https://github.com/eschulte/emacs-web-server" :branch "master")
  :defer)

(use-package whisper ;; Speech-To-Text; STT
  :vc (:url "https://github.com/natrys/whisper.el" :branch "master")
  :bind ( :map global-map
          ("<f9>" . whisper-run))
  :custom
  (whisper-install-directory (expand-cache-path "whisper/install/"))
  (whisper-model "medium.en")
  (whisper-language "en")
  (whisper-recording-timeout 300) ;; 5 min
  (whisper-return-cursor 'start)
  (whisper-return-cursor-to-start nil) ;; allows me to keep typing
  (whisper-use-threads (1- (num-processors)))
  :hook
  (whisper-before-transcription . whisper-set-recording-filename)
  (whisper-before-transcription . whisper-set-send-to-claude)
  (whisper-after-transcription . whisper-send-transcription-to-claude)
  (whisper-after-transcription . whisper-append-org-recording-link)
  :init
  (defvar whisper-send-to-claude nil
    "Whether the current transcription is sent to Claude Code.")
  (defun whisper-claude ()
    "Record speech and send the transcription to Claude Code."
    (interactive)
    (whisper-run))
  (defun whisper-set-send-to-claude ()
    (setq whisper-send-to-claude (eq this-command 'whisper-claude)))
  (defun whisper-send-transcription-to-claude ()
    (when whisper-send-to-claude
      (setq whisper-send-to-claude nil)
      (claude-code-ide-send-prompt (string-trim (buffer-string)))
      ;; (claude-code-ide-send-prompt "/speak")
      (erase-buffer)))
  (defvar whisper-recordings-dir (expand-cache-path "whisper/recordings/")
    "Whisper directory to store recordings.")
  (defun whisper-set-recording-filename ()
    (setq whisper--temp-file
          (expand-file-name (format-time-string "%Y-%m-%d %H:%M:%S.wav")
                            whisper-recordings-dir)))
  (defun whisper-append-org-recording-link ()
    "Append an org link to the recording when inserting into an org buffer."
    (when (and (not whisper-send-to-claude) ; do not add audio link when sending to claude from an org buffer.
               (with-current-buffer (marker-buffer whisper--marker)
                 (derived-mode-p 'org-mode)))
      (goto-char (point-max))
      (insert (format " [[file:%s][%s]]"
                      (abbreviate-file-name whisper--temp-file)
                      (file-name-nondirectory whisper--temp-file)))))
  (defun whisper-replay (&optional file)
    "Replay the last temporary recording."
    (interactive (list
                  (when current-prefix-arg
                    (read-file-name "File: " whisper-recordings-dir))))
    (setq whisper--temp-file (or file whisper--temp-file))
    (mpv-play whisper--temp-file))
  (defun whisper-sox-record-command (record-command output-file)
    "Record with sox; FFmpeg's avfoundation input drops audio buffers."
    (if whisper--ffmpeg-input-file
        (funcall record-command output-file)
      `("rec" "-q" "-V1" "-c" "1" "-r" "16000" "-b" "16" ,output-file
        "trim" "0" ,(number-to-string whisper-recording-timeout))))
  (when (executable-find "rec")
    (advice-add 'whisper--record-command :around #'whisper-sox-record-command))
  (defvar whisper-recording-overlay nil
    "Overlay marking the transcription insertion point while recording.")
  (defun whisper-recording-indicator ()
    (if (char-displayable-p ?🎤)
        "🎤"
      (propertize "⦿" 'face 'error)))
  (defun whisper-toggle-recording-overlay (command phase)
    (when (eq phase 'recording)
      (when (overlayp whisper-recording-overlay)
        (delete-overlay whisper-recording-overlay)
        (setq whisper-recording-overlay nil))
      (when (and (eq command :show) (marker-buffer whisper--marker))
        (setq whisper-recording-overlay
              (make-overlay whisper--marker whisper--marker (marker-buffer whisper--marker)))
        (overlay-put whisper-recording-overlay 'before-string (whisper-recording-indicator)))))
  (advice-add 'whisper--setup-mode-line :after #'whisper-toggle-recording-overlay)
  (with-eval-after-load 'ghostel
    (bind-keys :map ghostel-semi-char-mode-map
               ("<f8>" . whisper-claude)
               ("<f9>" . whisper-run))))

(use-package writeroom-mode
  :bind ( :map global-leader-map
          ("m w" . writeroom-mode)
          ("m W" . global-writeroom-mode))
  :custom
  (writeroom-fullscreen-effect 'maximized)
  (writeroom-width fill-column)
  ;; Default reserves room for the line numbers we are about to hide.
  (writeroom-added-width-left 0)
  (writeroom-local-effects '(writeroom-toggle-line-numbers))
  (writeroom-mode-line t)
  :init
  (defvar-local writeroom-line-numbers-restore nil)
  (defun writeroom-toggle-line-numbers (arg)
    "Hide line numbers while `writeroom-mode' is active."
    (cond ((> arg 0)
           (setq writeroom-line-numbers-restore (bound-and-true-p display-line-numbers-mode))
           (display-line-numbers-mode -1))
          (writeroom-line-numbers-restore
           (display-line-numbers-mode 1)))))

(use-package xclip
  :demand
  :config
  (xclip-mode))

(use-package yasnippet
  ;; https://joaotavora.github.io/yasnippet/index.html
  :defer 2
  :custom
  (yas-snippet-dirs `(,(locate-user-emacs-file "snippets")))
  :config
  (yas-global-mode 1))

(use-package zoxide
  :bind
  ( :map search-map
    ("d" . zoxide-travel)
    ("D" . zoxide-find-file)))

(provide 'emacs-packages)
;;; emacs-packages.el ends here
