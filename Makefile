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
# Android, root (system files under /) on Linux only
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

# NetworkManager only runs dispatcher hooks owned by root, they are copied
NM_HOOKS := $(wildcard dispatcher.d/*)
NM_HOOKS_DIR := /etc/NetworkManager/dispatcher.d

# systemd-logind cannot read under /home, its settings are copied
LOGIND_CONF := $(wildcard logind.d/*.conf)
LOGIND_CONF_DIR := /etc/systemd/logind.conf.d

# The user services make stow starts, emacs.service apart
USER_UNITS := tailscale-systray.service ssh-agent.socket notes-sync.timer \
    email-sync.timer airlock-dashboard.service

# Termux 0.119 and later ignore a linked termux.properties, its settings are
# copied
TERMUX_PROPERTIES := $(wildcard termux/.termux/*.properties)

ZSH_FILES := home/.zshenv home/.zprofile home/.zshrc \
    $(wildcard home/.zsh/core/*.zsh home/.zsh/tools/*.zsh home/.zsh/functions/* \
    macos/.zsh/tools/*.zsh termux/.zsh/core/*.zsh)

.PHONY: help bootstrap stow unstow dry-run theme lint _dirs _requirements

help: ## Show this help menu and exit
	@echo "Usage: make [TARGET ...]"
	@echo ""
	@grep --no-filename -E '^[a-zA-Z_%-]+:.*?## .*$$' $(MAKEFILE_LIST) | \
		awk 'BEGIN {FS = ":.*?## "}; {printf "%-15s %s\n", $$1, $$2}'

# SELinux relabelling only applies on Fedora, Debian has no semanage/restorecon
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
	@echo '$(INFO)** Stowing system files to /$(SGR0)'
	@sudo stow $(STOW_OPTS) --target '/' --restow root
ifeq ($(SELINUX),yes)
	@echo '$(INFO)** Labelling root/etc as /etc for SELinux$(SGR0)'
	-@sudo semanage fcontext -a -e /etc '$(CURDIR)/root/etc' 2>/dev/null
	@sudo restorecon -R '$(CURDIR)/root/etc'
endif
	@if [ -d '$(NM_HOOKS_DIR)' ]; then \
		echo '$(INFO)** Installing NetworkManager hooks$(SGR0)'; \
		sudo install -o root -g root -m 755 $(NM_HOOKS) '$(NM_HOOKS_DIR)'; \
	fi
ifeq ($(SELINUX),yes)
	@if [ -d '$(NM_HOOKS_DIR)' ]; then sudo restorecon -R '$(NM_HOOKS_DIR)'; fi
endif
	@echo '$(INFO)** Installing the logind settings$(SGR0)'
	@sudo install -d -m 755 '$(LOGIND_CONF_DIR)'
	@sudo install -o root -g root -m 644 $(LOGIND_CONF) '$(LOGIND_CONF_DIR)'
ifeq ($(SELINUX),yes)
	@sudo restorecon -R '$(LOGIND_CONF_DIR)'
endif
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
	@echo '$(INFO)** Unstowing system files from /$(SGR0)'
	@sudo stow $(STOW_OPTS) --target '/' --delete root
ifeq ($(SELINUX),yes)
	-@sudo semanage fcontext -d -e /etc '$(CURDIR)/root/etc' 2>/dev/null
	@sudo restorecon -R '$(CURDIR)/root/etc'
endif
	@echo '$(INFO)** Removing NetworkManager hooks$(SGR0)'
	@sudo rm -f $(addprefix $(NM_HOOKS_DIR)/,$(notdir $(NM_HOOKS)))
	@echo '$(INFO)** Removing the logind settings$(SGR0)'
	@sudo rm -f $(addprefix $(LOGIND_CONF_DIR)/,$(notdir $(LOGIND_CONF)))
	-@sudo systemctl reload systemd-logind.service
endif
	@echo ''
	@echo '$(SUCCESS)*** Successfully removed all symlinks$(SGR0)'

dry-run: _requirements ## Show what would be linked (no changes made)
	@echo '$(INFO)** Dry run - no changes will be made$(SGR0)'
	@stow -n -v2 --restow --no-folding $(STOW_IGNORE) --target "$(HOME)" $(PACKAGES) 2>&1 || true
ifeq ($(filter Darwin,$(UNAME))$(HOME_ONLY),)
	@stow -n -v2 --restow --no-folding $(STOW_IGNORE) --target '/' root 2>&1 || true
endif

theme: ## Regenerate app colour and font configs from theme/palette and reload sway or the macOS bar
	@sh theme/build.sh
	@echo '$(SUCCESS)*** Theme files regenerated$(SGR0)'

lint: ## Syntax-check all shell scripts (shellcheck + zsh -n)
	@grep -rlE '^#!.*\b(ba)?sh$$' bootstrap.sh home root macos dispatcher.d theme | xargs shellcheck
	@shellcheck home/.local/lib/*.sh macos/.local/lib/*.sh
	@printf '%s\0' $(ZSH_FILES) | xargs -0 -n1 zsh -n
	@echo '$(SUCCESS)*** Lint passed$(SGR0)'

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
