# No path, Termux has no /bin
SHELL := bash

# Colours only when there is a terminal to show them, Termux starts without tput
TPUT    := $(if $(and $(TERM),$(shell command -v tput)),tput,true)
SUCCESS := $(shell $(TPUT) setaf 40)
INFO    := $(shell $(TPUT) setaf 111)
WARNING := $(shell $(TPUT) setaf 178)
SGR0    := $(shell $(TPUT) sgr0)

# --no-folding keeps every directory real under the target, so files apps
# write into stowed dirs (ssh keys, systemd wants) never land in the repo
# Finder drops .DS_Store into any dir it opens, in the packages they would
# clash with the ones already under ~ and abort the whole stow
STOW_IGNORE := --ignore='\.DS_Store'
# Expanded on use, as Termux adds to STOW_IGNORE below
STOW_OPTS = --verbose=1 --no-folding $(STOW_IGNORE)
# --restow and --delete only act on the packages named after them, before them
# stow neither prunes stale links nor splits up folded directories

# home is stowed everywhere, macos on top of it on a Mac, termux in Termux on
# Android
UNAME := $(shell uname -s)
TERMUX := $(filter Android,$(shell uname -o 2>/dev/null))
ifeq ($(UNAME),Darwin)
PACKAGES := home macos
else ifneq ($(TERMUX),)
PACKAGES := home termux
# Only zsh, tmux and ssh, the first three ignore all but what they name
STOW_IGNORE += --ignore='^(?!\.(config|ssh|zsh|zshenv|zshrc)(/|$$)).*' \
    --ignore='^\.config/(?!tmux(/|$$)).*' \
    --ignore='^\.zsh/tools/(?!(10-syntax-highlighting|20-ssh|20-tmux)\.zsh$$).*' \
    --ignore='^\.zsh/functions/(local-ip|o)'
else
PACKAGES := home
endif

# Termux, and the distributions it runs in PRoot, have no systemd and no system
# of their own to configure, only the links under ~ apply there
HOME_ONLY := $(TERMUX)$(findstring PRoot,$(shell uname -r))

# launchd skips links in ~/Library/LaunchAgents, the agents are copied
LAUNCH_AGENTS := $(wildcard launchd/*.plist)
AGENTS_DIR := $(HOME)/Library/LaunchAgents

# System files under /, on Linux only. Copied and owned by root, as some run
# commands as root and a link would let whoever can write here change them.
# NetworkManager also skips hooks root does not own, and systemd-logind cannot
# read under /home
SYSTEM_FILES := $(patsubst root/%,/%,$(shell find root -type f))

# The user services make stow starts, emacs.service apart
USER_UNITS := tailscale-systray.service ssh-agent.socket notes-sync.timer \
    email-sync.timer airlock-dashboard.service

# Termux 0.119 and later ignore a linked termux.properties, its settings are
# copied
TERMUX_PROPERTIES := $(wildcard termux/.termux/*.properties)

ZSH_FILES := home/.zshenv home/.zprofile home/.zshrc \
    $(wildcard home/.zsh/core/*.zsh home/.zsh/tools/*.zsh home/.zsh/functions/* \
    macos/.zsh/tools/*.zsh termux/.zsh/core/*.zsh)

.PHONY: help bootstrap stow unstow dry-run theme lint test _dirs _requirements

help: ## Show this help menu and exit
	@echo "Usage: make [TARGET ...]"
	@echo ""
	@grep --no-filename -E '^[a-zA-Z_%-]+:.*?## .*$$' $(MAKEFILE_LIST) | \
		awk 'BEGIN {FS = ":.*?## "}; {printf "%-15s %s\n", $$1, $$2}'

# SELinux relabelling only applies on Fedora, Debian has no restorecon
SELINUX := $(shell command -v selinuxenabled >/dev/null && selinuxenabled && echo yes)

bootstrap: ## Provision a fresh Fedora, Debian, macOS or Termux install (packages, services, stow)
	@./bootstrap.sh

stow: _requirements _dirs ## Stow all the dotfiles
	@stow $(STOW_OPTS) --target "$(HOME)" --restow $(PACKAGES)
ifeq ($(UNAME),Darwin)
	@echo '$(INFO)** Loading launch agents$(SGR0)'
	@mkdir -p '$(AGENTS_DIR)'
	@for f in $(LAUNCH_AGENTS); do \
		dst='$(AGENTS_DIR)'/$${f##*/}; \
		launchctl bootout gui/$$(id -u) "$$dst" 2>/dev/null || true; \
		install -m 644 "$$f" "$$dst"; \
		launchctl bootstrap gui/$$(id -u) "$$dst"; \
	done
	@echo '$(INFO)** Starting AeroSpace and Emacs$(SGR0)'
	@if pgrep -x AeroSpace >/dev/null; then aerospace reload-config; \
		else open -a AeroSpace || echo '$(WARNING)*** AeroSpace is not installed$(SGR0)'; fi
	@emacsclient -e '(progn)' &>/dev/null || brew services start emacs-plus@31
else ifneq ($(TERMUX),)
	@echo '$(INFO)** Installing the Termux app settings$(SGR0)'
# Leaves an unchanged file alone, so the backup stays the one it replaced
	@install -C -b -m 600 $(TERMUX_PROPERTIES) '$(HOME)/.termux'
	-@termux-reload-settings
else ifeq ($(HOME_ONLY),)
	@echo '$(INFO)** Installing the system files$(SGR0)'
	@for f in $(SYSTEM_FILES); do \
		mode=644; if [ -x "root$$f" ]; then mode=755; fi; \
		sudo install -D -o root -g root -m $$mode "root$$f" "$$f" || exit 1; \
	done
ifeq ($(SELINUX),yes)
	@sudo restorecon $(SYSTEM_FILES)
endif
# For the drop-ins, which their services take when they next start
	-@sudo systemctl daemon-reload
# Not restarted, that can end the graphical session
	-@sudo systemctl reload systemd-logind.service
	@echo '$(INFO)** Enabling user services$(SGR0)'
	@systemctl --user daemon-reload
	@systemctl --user enable --now $(USER_UNITS)
	@systemctl --user enable emacs.service
# An Emacs already serving (a GUI session or a daemon started by ec) owns the
# server socket, a second daemon would exit and loop until start-limit-hit
	@emacsclient -e '(progn)' &>/dev/null || systemctl --user start emacs.service
endif
	@echo ''
	@echo '$(SUCCESS)*** Successfully linked all dotfiles$(SGR0)'

unstow: _requirements ## Remove all symlinks
ifeq ($(filter Darwin,$(UNAME))$(HOME_ONLY),)
# Before their unit files go. Emacs is left running, it may hold unsaved work
	@echo '$(INFO)** Disabling user services$(SGR0)'
	-@systemctl --user disable --now $(USER_UNITS)
	-@systemctl --user disable emacs.service
endif
	@stow $(STOW_OPTS) --target "$(HOME)" --delete $(PACKAGES)
ifeq ($(UNAME),Darwin)
	@echo '$(INFO)** Removing launch agents$(SGR0)'
	@for f in $(LAUNCH_AGENTS); do \
		dst='$(AGENTS_DIR)'/$${f##*/}; \
		launchctl bootout gui/$$(id -u) "$$dst" 2>/dev/null || true; \
		rm -f "$$dst"; \
	done
else ifneq ($(TERMUX),)
	@echo '$(INFO)** Removing the Termux app settings$(SGR0)'
	@rm -f $(addprefix '$(HOME)'/.termux/,$(notdir $(TERMUX_PROPERTIES)))
	-@termux-reload-settings
else ifeq ($(HOME_ONLY),)
	-@systemctl --user daemon-reload
	@echo '$(INFO)** Removing the system files$(SGR0)'
	@sudo rm -f $(SYSTEM_FILES)
	-@sudo systemctl daemon-reload
	-@sudo systemctl reload systemd-logind.service
endif
	@echo ''
	@echo '$(SUCCESS)*** Successfully removed all symlinks$(SGR0)'

dry-run: _requirements ## Show what would be linked or copied (no changes made)
	@echo '$(INFO)** Dry run - no changes will be made$(SGR0)'
	@stow -n -v2 --restow --no-folding $(STOW_IGNORE) --target "$(HOME)" $(PACKAGES) 2>&1 || true
ifeq ($(filter Darwin,$(UNAME))$(HOME_ONLY),)
	@for f in $(SYSTEM_FILES); do \
		if [ -L "$$f" ] || ! cmp -s "root$$f" "$$f"; then echo "COPY: $$f"; fi; \
	done
endif

theme: ## Regenerate app colour and font configs from theme/palette and reload sway or the macOS bar
	@sh theme/build.sh
	@echo '$(SUCCESS)*** Theme files regenerated$(SGR0)'

lint: ## Syntax-check all shell scripts (shellcheck + zsh -n)
	@grep -rlE '^#!.*\b(ba)?sh$$' bootstrap.sh home root macos theme | xargs shellcheck
	@shellcheck home/.local/lib/*.sh macos/.local/lib/*.sh \
		tests/*.bash tests/*/*.bash tests/*/*.bats
	@printf '%s\0' $(ZSH_FILES) | xargs -0 -n1 zsh -n
	@echo '$(SUCCESS)*** Lint passed$(SGR0)'

# Such as make test TESTS=tests/zsh
TESTS := tests

test: ## Test the scripts with bats, all of them or those in TESTS
	@BATS_TEST_TIMEOUT=60 bats --print-output-on-failure --recursive $(TESTS)

_dirs:
	@install -d -m 700 ~/.ssh
	@# a dangling ~/.ssh/sockets link (old stow layout, home dir copied from
	@# another machine) makes mkdir -p fail with 'File exists', drop it first
	@if [ -L ~/.ssh/sockets ] && [ ! -e ~/.ssh/sockets ]; then rm ~/.ssh/sockets; fi
	@mkdir -p ~/.ssh/sockets
ifeq ($(TERMUX),)
	@install -d -m 700 ~/.gnupg ~/.gnupg-card
	@mkdir -p ~/.local/bin ~/.config/Yubico ~/taildrop
else
	@install -d -m 700 ~/.termux
endif

_requirements:
	@stow --version >/dev/null 2>&1 || (echo '$(WARNING)*** Stow is required$(SGR0)'; exit 1)
