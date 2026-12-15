.PHONY: \
	install-packages \
	install-apt-packages \
	install-brew-packages \
	install-scripts \
	install-janet-deps \
	install-cargo \
	install-cargo-deps \
	uninstall-scripts \
	reinstall-scripts \
	install-configs \
	uninstall-configs \
	default-shell-fish \
	test \
	test-accept \
	clean

BIN_DIR := ~/.local/bin

PACKAGES += autoconf			 # Generates configure scripts for builds
PACKAGES += bat                  # cat clone with syntax highlighting
PACKAGES += btop				 # Interactive resource monitor
PACKAGES += direnv				 # Loads per-directory environment variables
APT_PACKAGES += emacs			# Emacs Editor
BREW_PACKAGES += fd				 # Fast, user-friendly alternative to find
APT_PACKAGES += fd-find          # Fast, user-friendly alternative to find
PACKAGES += ffmpeg				 # Emacs package dependency for tmr, whisper, etc
PACKAGES += fish				 # Friendly interactive shell
PACKAGES += fzf					 # Command-line fuzzy finder
PACKAGES += gcc					 # GNU compiler collection
PACKAGES += gh					 # GitHub CLI
PACKAGES += git					 # Version control system
PACKAGES += git-delta			 # Syntax-highlighting pager for git diffs
PACKAGES += gnupg				 # GPG encryption and signing
BREW_PACKAGES += janet			 # Janet programming language
# APT_PACKAGES += janet			 # Janet programming language
PACKAGES += jq					 # Command-line JSON processor
PACKAGES += ledger				 # Ledger
BREW_PACKAGES += libgccjit		 # GCC JIT library for Emacs native-comp
# APT_PACKAGES += libgccjit		 # GCC JIT library for Emacs native-comp
BREW_PACKAGES += libgit2		 # Git C library (used by delta)
PACKAGES += mailutils			 # Mail Utils for Emacs
PACKAGES += mpv					 # Command-line media player
PACKAGES += ripgrep				 # Fast recursive grep
PACKAGES += socat				 # Dependency for emacs-mcp-server
BREW_PACKAGES += sox			 # Emacs whisper recording (ffmpeg avfoundation drops audio)
PACKAGES += stow				 # Symlink farm manager for dotfiles
BREW_PACKAGES += tlrc			 # tldr client for simplified man pages
# APT_PACKAGES += tlrc			 # tldr client for simplified man pages
BREW_PACKAGES += tree-sitter	 # Incremental parser for syntax highlighting
APT_PACKAGES += tree-sitter-cli  # Incremental parser for syntax highlighting
APT_PACKAGES += ufw				 # Firewall
PACKAGES += zoxide				 # Smarter cd that learns frequent dirs

UNAME_S := $(shell uname -s)

install-packages:
ifeq ($(UNAME_S),Darwin)
	$(MAKE) install-brew-packages
else ifeq ($(UNAME_S),Linux)
	$(MAKE) install-apt-packages
else
	$(error Unsupported OS: $(UNAME_S))
endif

BREW_CASKS += font-jetbrains-mono-nerd-font  # JetBrains Mono patched with Nerd Font icons
BREW_CASKS += font-iosevka					 # Iosevka (monospace, fixed-pitch)
BREW_CASKS += font-iosevka-aile				 # Iosevka Aile (sans-serif, variable-pitch)
BREW_CASKS += font-iosevka-etoile			 # Iosevka Etoile (serif, variable-pitch)
BREW_CASKS += ghostty                        # GPU-accelerated terminal emulator
BREW_CASKS += d12frosted/emacs-plus/emacs-plus-app  # Emacs Plus app (auto-taps d12frosted/emacs-plus)

install-brew-packages:
	brew update
	brew install -yv --quiet $(BREW_PACKAGES) $(PACKAGES)
	brew install --cask $(BREW_CASKS)

install-apt-packages:
	apt-get update
	apt-get install -y --no-install-recommends $(APT_PACKAGES) $(PACKAGES)
	apt-get autoremove -y --purge
	apt-get clean

install-apt-ghostty:
	/bin/bash -c "$(curl -fsSL https://raw.githubusercontent.com/mkasberg/ghostty-ubuntu/HEAD/install.sh)"

install-cargo:
	curl https://sh.rustup.rs -sSf | sh

install-cargo-deps:
	cargo install emacs-lsp-booster

CONFIGS := claude emacs fish ghostty git psql neomutt
FOLDED_CONFIGS := emacs-snippets # To fold means to symlink to folder.

install-configs:
	stow --no-folding $(CONFIGS)
	stow $(FOLDED_CONFIGS)

uninstall-configs:
	stow --delete $(FOLDED_CONFIGS)
	stow --no-folding --delete $(CONFIGS)

default-shell-fish:
	grep -qxF "$$(command -v fish)" /etc/shells || command -v fish | sudo tee -a /etc/shells
	chsh -s "$$(command -v fish)"

install-janet-deps:
	jpm install sh spork judge
	jpm install https://github.com/CFiggers/janet-lsp

install-scripts:
	jpm quickbin scripts/speak_to_plain_text.janet $(BIN_DIR)/speak-to-plain-text
	jpm quickbin scripts/gh-pr-report.janet $(BIN_DIR)/gh-pr-report
	rm -f $(BIN_DIR)/*.c

uninstall-scripts:
	rm -f $(BIN_DIR)/speak-to-plain-text

reinstall-scripts: uninstall-scripts install-scripts

test:
	judge scripts

test-accept:
	judge --accept scripts

clean:
	rm -f $(BIN_DIR)/*.c
	rm -rf janet-lsp
	rm -rf build/
