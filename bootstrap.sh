#!/usr/bin/env bash
#
# bootstrap.sh - provision a fresh Fedora, Debian, macOS or Termux install from
# these dotfiles
#
# Enables the third-party repositories, installs everything listed in
# packages/dnf.txt (Fedora) or packages/apt.txt (Debian / Raspberry Pi OS)
# and packages/flatpak.txt, or in packages/Brewfile on macOS (installing
# Homebrew first), installs the Ocrab Nerd Font
# (github.com/smallwat3r/ocrab-font), enables the system services those
# packages need and makes zsh the login shell, or applies the macOS settings
# (macos-setup), stows the dotfiles, then sets up the Emacs config
# (github.com/smallwat3r/emacs), claude-airlock
# (github.com/smallwat3r/claude-airlock), firefox-wm
# (github.com/smallwat3r/firefox-wm) and the QMK CLI. Safe to re-run, every
# step is idempotent.
#
# On macOS it starts under the system bash 3.2, keep the shared steps
# working there.
#
# Termux on Android only gets packages/termux.txt, zsh as its shell and the few
# dotfiles that apply there.
#
# Usage: ./bootstrap.sh
#
set -euo pipefail

cd "$(dirname "$(realpath "$0")")"

# PRoot, as in the distributions Termux runs, has no systemd and no system of
# its own to provision
if [[ $(uname -r) == *PRoot* ]]; then
  echo 'Nothing to provision in PRoot, run make stow instead' >&2
  exit 1
fi

if [ "$(uname -s)" = Darwin ]; then
  DISTRO=macos
elif [ "$(uname -o)" = Android ]; then
  DISTRO=termux
else
  # shellcheck source=/dev/null
  . /etc/os-release
  case "$ID" in
    fedora) DISTRO=fedora ;;
    debian|raspbian) DISTRO=debian ;;
    *) echo "Unsupported distribution: $ID" >&2; exit 1 ;;
  esac
fi

COPRS=(
  erikreider/swayosd     # swayosd
  erovia/dfu-programmer  # dfu-programmer
  tofik/nwg-shell        # nwg-look, nwg-displays, cliphist
)

REPO_FILES=(
  https://download.docker.com/linux/fedora/docker-ce.repo
  https://pkgs.tailscale.com/stable/fedora/tailscale.repo
  https://rpm.releases.hashicorp.com/fedora/hashicorp.repo  # terraform
  https://repo.ivpn.net/stable/fedora/generic/ivpn.repo
  https://negativo17.org/repos/fedora-multimedia.repo      # steam, displaylink
)

# Linux only, macOS has apps rather than services (see the end)
if [ "$DISTRO" = fedora ]; then
  SERVICES=(
    clamav-freshclam
    docker
    earlyoom
    input-remapper
    ivpn-service
    pcscd.socket  # smart card daemon, needed by yubikey-manager
    tailscaled
  )
  GROUPS_=(docker vboxusers)
else
  SERVICES=(
    docker
    earlyoom
    input-remapper-daemon  # input-remapper.service is only an alias here
    pcscd.socket
    tailscaled
  )
  GROUPS_=(docker)
fi

step() { printf '\n\033[1;34m==> %s\033[0m\n' "$1"; }
warn() { printf '\033[1;33m!!  %s\033[0m\n' "$1" >&2; }

installed() { rpm -q "$1" >/dev/null 2>&1; }

# Package names from a manifest, skipping comments and blank lines
manifest() { awk '!/^[[:space:]]*(#|$)/ {print $1}' "$1"; }

add_repo() {
  sudo dnf config-manager addrepo --overwrite "$@"
}

enable_repos() {
  if [ "$DISTRO" = debian ]; then enable_repos_debian; else enable_repos_fedora; fi
}

enable_repos_debian() {
  step 'Enabling repositories'
  local keyring=/usr/share/keyrings/tailscale-archive-keyring.gpg
  local base="https://pkgs.tailscale.com/stable/debian/$VERSION_CODENAME"
  if [ ! -s "$keyring" ]; then
    # Not piped to tee, a failed download would leave an empty keyring there
    # and the next run would keep it
    local tmp
    tmp=$(mktemp)
    curl -fsSL -o "$tmp" "$base.noarmor.gpg"
    sudo install -m 644 "$tmp" "$keyring"
    rm -f "$tmp"
  fi
  curl -fsSL "$base.tailscale-keyring.list" |
    sudo tee /etc/apt/sources.list.d/tailscale.list >/dev/null
  sudo apt-get update
}

enable_repos_fedora() {
  step 'Enabling repositories'
  local FEDORA
  FEDORA=$(rpm -E %fedora)

  installed rpmfusion-free-release || sudo dnf install -y \
    "https://mirrors.rpmfusion.org/free/fedora/rpmfusion-free-release-$FEDORA.noarch.rpm" \
    "https://mirrors.rpmfusion.org/nonfree/fedora/rpmfusion-nonfree-release-$FEDORA.noarch.rpm"

  installed terra-release || sudo dnf install -y \
    --repofrompath "terra,https://repos.fyralabs.com/terra$FEDORA" \
    --setopt "terra.gpgkey=https://repos.fyralabs.com/terra$FEDORA/key.asc" \
    terra-release

  # Installing the keybase rpm also installs its repository
  installed keybase || sudo dnf install -y https://prerelease.keybase.io/keybase_amd64.rpm

  local repo
  for repo in "${REPO_FILES[@]}"; do
    add_repo --from-repofile="$repo"
  done

  add_repo --id=google-cloud-cli \
    --set=name='Google Cloud CLI' \
    --set=baseurl=https://packages.cloud.google.com/yum/repos/cloud-sdk-el10-x86_64 \
    --set=gpgkey=https://packages.cloud.google.com/yum/doc/rpm-package-key-v10.gpg \
    --set=gpgcheck=1

  add_repo --id=balena-etcher \
    --set=name='balena-etcher' \
    --set=baseurl="https://dl.cloudsmith.io/public/balena/etcher/rpm/fedora/$FEDORA/\$basearch" \
    --set=gpgkey=https://dl.cloudsmith.io/public/balena/etcher/gpg.70528471AFF9A051.key \
    --set=gpgcheck=1 \
    --set=repo_gpgcheck=1

  local copr
  for copr in "${COPRS[@]}"; do
    sudo dnf -y copr enable "$copr"
  done
}

# The official installer, it installs the Command Line Tools too and asks
# for the password. Then brew on PATH for the rest of the run.
install_homebrew() {
  step 'Installing Homebrew'
  local brew
  if [ ! -x /opt/homebrew/bin/brew ] && [ ! -x /usr/local/bin/brew ]; then
    /bin/bash -c "$(curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh)"
  fi
  for brew in /opt/homebrew/bin/brew /usr/local/bin/brew; do
    if [ -x "$brew" ]; then
      eval "$("$brew" shellenv)"
      break
    fi
  done
  export HOMEBREW_NO_ANALYTICS=1
}

install_packages() {
  if [ "$DISTRO" = macos ]; then
    step 'Installing Homebrew packages'
    # One cask failing (a download, a licence) leaves the rest installed
    brew bundle --file=packages/Brewfile ||
      warn 'some Homebrew packages failed, re-run brew bundle --file=packages/Brewfile'
    return
  fi
  if [ "$DISTRO" = termux ]; then
    step 'Installing Termux packages'
    manifest packages/termux.txt | xargs pkg install -y
    return
  fi
  if [ "$DISTRO" = debian ]; then
    step 'Installing apt packages'
    # Take the default answer to debconf prompts (e.g. iperf3 asking to
    # run as a daemon) instead of stopping on a dialog
    manifest packages/apt.txt |
      xargs sudo DEBIAN_FRONTEND=noninteractive apt-get install -y
    install_debian_extras
    install_flatpaks
    return
  fi

  step 'Installing dnf packages'
  # One package gone from the repositories leaves the rest installed
  manifest packages/dnf.txt | xargs sudo dnf install -y --skip-unavailable

  install_flatpaks
}

install_flatpaks() {
  step 'Installing flatpaks'
  sudo flatpak remote-add --if-not-exists flathub https://dl.flathub.org/repo/flathub.flatpakrepo
  sudo flatpak remote-modify --no-filter flathub

  # Some apps are x86_64 only, skip what Flathub does not build for this
  # architecture (e.g. arm64 on a Raspberry Pi)
  local app apps=()
  while read -r app; do
    if flatpak remote-info flathub "$app" >/dev/null 2>&1; then
      apps+=("$app")
    else
      warn "$app is not available for $(flatpak --default-arch), skipping"
    fi
  done < <(manifest packages/flatpak.txt)
  [ "${#apps[@]}" -eq 0 ] || flatpak install -y flathub "${apps[@]}"
}

# Things Fedora packages that Debian does not, or names differently
install_debian_extras() {
  install_audio_idle_inhibit

  step 'Installing rbw'
  command -v rbw >/dev/null || [ -x ~/.cargo/bin/rbw ] ||
    cargo install --locked rbw ||
    warn 'rbw failed to build (Debian rustc may be too old), try rustup'

  install_foot
  install_fzf
  generate_locale

  # Debian ships fd as fdfind, launcher-dir calls fd
  mkdir -p ~/.local/bin
  [ -e ~/.local/bin/fd ] || ln -s /usr/bin/fdfind ~/.local/bin/fd

  install_sway_session
}

# Installed as root, so built from a commit that is known (November 2025) rather
# than from what is on its main branch that day
AUDIO_IDLE_INHIBIT_COMMIT=1da8bdcf8b1d495b4e776492a30e9109bfb3735d

install_audio_idle_inhibit() {
  step 'Building sway-audio-idle-inhibit'
  if command -v sway-audio-idle-inhibit >/dev/null; then return; fi
  local src
  src=$(mktemp -d)
  git init -q "$src"
  git -C "$src" fetch -q --depth 1 \
    https://github.com/ErikReider/SwayAudioIdleInhibit.git "$AUDIO_IDLE_INHIBIT_COMMIT"
  git -C "$src" checkout -q FETCH_HEAD
  meson setup "$src/build" "$src" --prefix=/usr/local --buildtype=release
  ninja -C "$src/build"
  sudo ninja -C "$src/build" install
  rm -rf "$src"
}

# Debian's foot (1.21 in trixie) rejects the [colors-dark] section the
# theme generates, which needs 1.25+, so build the upstream release,
# checksum-verified, into /usr/local against the packaged libraries.
FOOT_VERSION=1.28.0
FOOT_SHA256=ee73c292a4b457004b38c2df178eac025ab0b849fdd9e13253c1f8b5cf110710

install_foot() {
  # The packaged one would shadow it wherever /usr/bin comes first on PATH
  if dpkg-query -W -f='${Status}' foot 2>/dev/null | grep -q 'ok installed'; then
    step 'Removing the packaged foot'
    sudo apt-get remove -y foot
  fi
  step 'Building foot'
  if [ -x /usr/local/bin/foot ] &&
     [ "$(/usr/local/bin/foot --version | cut -d' ' -f3)" = "$FOOT_VERSION" ]; then
    return
  fi
  local tmp file src
  tmp=$(mktemp -d)
  file="foot-$FOOT_VERSION.tar.gz"
  src="$tmp/foot-$FOOT_VERSION"
  curl -fsSL -o "$tmp/$file" \
    "https://codeberg.org/dnkl/foot/releases/download/$FOOT_VERSION/$file"
  echo "$FOOT_SHA256  $tmp/$file" | sha256sum -c --quiet -
  tar -xzf "$tmp/$file" -C "$tmp"
  # nodownload: fail on a missing -dev package rather than fetch fcft or
  # tllist unverified as subprojects. terminfo comes from ncurses-term.
  meson setup "$src/build" "$src" --prefix=/usr/local --buildtype=release \
    --wrap-mode=nodownload -Dterminfo=disabled -Dtests=false
  ninja -C "$src/build"
  sudo ninja -C "$src/build" install
  rm -rf "$tmp"
}

# Debian's fzf (0.60) rejects the ctrl-left/ctrl-right/ctrl-bs key names
# the launchers and FZF_DEFAULT_OPTS bind, so take the upstream release,
# checksum-verified, into ~/.local/bin (ahead of /usr/bin on PATH). The
# checksums are kept here, as whoever can replace a release can replace the ones
# published next to it.
FZF_VERSION=0.75.0
FZF_SHA256_AMD64=0d6640f83582d991cf429754baad64b07e3a4e439a6019670f4b91da1314141c
FZF_SHA256_ARM64=bd0717badb6a5620387e014bb94209aac4d9eab6ab77b5348eabb0833aeb4d59

install_fzf() {
  step 'Installing fzf'
  if [ -x ~/.local/bin/fzf ] &&
     [ "$(~/.local/bin/fzf --version | cut -d' ' -f1)" = "$FZF_VERSION" ]; then
    return
  fi
  local arch sum tmp file
  case "$(uname -m)" in
    aarch64) arch=arm64 sum=$FZF_SHA256_ARM64 ;;
    x86_64) arch=amd64 sum=$FZF_SHA256_AMD64 ;;
    *) warn "no fzf build for $(uname -m), keeping the packaged one"; return ;;
  esac
  tmp=$(mktemp -d)
  file="fzf-$FZF_VERSION-linux_$arch.tar.gz"
  curl -fsSL -o "$tmp/$file" \
    "https://github.com/junegunn/fzf/releases/download/v$FZF_VERSION/$file"
  echo "$sum  $tmp/$file" | sha256sum -c --quiet -
  tar -xzf "$tmp/$file" -C "$tmp" fzf
  install -D -m 755 "$tmp/fzf" ~/.local/bin/fzf
  rm -rf "$tmp"
}

# .zshenv exports LANG=en_US.UTF-8, Raspberry Pi OS only generates the
# locale picked at install (en_GB here), so glibc and GTK fall back to C.
generate_locale() {
  locale -a | grep -qix 'en_US.utf8' && return
  step 'Generating the en_US.UTF-8 locale'
  sudo sed -i 's/^# *\(en_US.UTF-8 UTF-8\)/\1/' /etc/locale.gen
  sudo locale-gen
}

# LightDM, unlike GDM, starts the session without the systemd user
# environment, so environment.d (PATH, EDITOR, SSH_AUTH_SOCK, ...) would
# never reach sway. Register a session that goes through sway-session,
# which loads it first.
install_sway_session() {
  step 'Registering the sway session'
  sudo tee /usr/share/wayland-sessions/sway-session.desktop >/dev/null <<EOF
[Desktop Entry]
Name=Sway (dotfiles)
Comment=sway with environment.d applied
Exec=$HOME/.local/bin/sway-session
Type=Application
DesktopNames=sway;wlroots
EOF
}

install_fonts() {
  step 'Installing fonts'
  local dir="$HOME/.local/share/fonts"
  [ "$DISTRO" = macos ] && dir="$HOME/Library/Fonts"
  mkdir -p "$dir"
  curl -fsSL -o "$dir/ocrab-nerd-font.otf" \
    https://github.com/smallwat3r/ocrab-font/releases/latest/download/ocrab-nerd-font.otf
  # macOS picks up ~/Library/Fonts by itself, the symbols come from the
  # font-symbols-only-nerd-font cask
  [ "$DISTRO" = macos ] && return
  if [ "$DISTRO" = debian ] && ! fc-list | grep -q 'Symbols Nerd Font Mono'; then
    # Not packaged on Debian, foot and waybar fall back to it for icons
    local tmp
    tmp=$(mktemp -d)
    curl -fsSL -o "$tmp/symbols.zip" \
      https://github.com/ryanoasis/nerd-fonts/releases/latest/download/NerdFontsSymbolsOnly.zip
    unzip -o -q "$tmp/symbols.zip" 'SymbolsNerdFontMono-Regular.ttf' -d "$dir"
    rm -rf "$tmp"
  fi
  fc-cache -f "$dir"
}

# Settings for the sway-like desktop: menu bar and Dock hidden, key
# repeat, the wallpaper, no competing window management
configure_macos() {
  step 'Applying macOS settings'
  macos/.local/bin/macos-setup
}

# A package that was not available leaves its service or group out, which must
# not stop the rest
enable_services() {
  step 'Enabling system services'
  local service
  for service in "${SERVICES[@]}"; do
    sudo systemctl enable --now "$service" || warn "could not enable $service"
  done

  step 'Adding user to groups'
  local group
  for group in "${GROUPS_[@]}"; do
    if getent group "$group" >/dev/null; then
      sudo usermod -aG "$group" "$USER"
    else
      warn "there is no group $group, skipping"
    fi
  done
}

# The terminals start tmux, which takes the login shell, bash on a fresh install.
# Not with chsh, which asks for the password again. By its path in /etc/shells
set_login_shell() {
  local zsh=/usr/bin/zsh
  [[ $(getent passwd "$USER" | cut -d: -f7) != */zsh ]] || return 0
  step 'Setting zsh as the login shell'
  if [ -x "$zsh" ]; then
    sudo usermod --shell "$zsh" "$USER"
  else
    warn "there is no $zsh, keeping the login shell"
  fi
}

stow_dotfiles() {
  step 'Stowing dotfiles'
  make stow
}

clone() { [ -d "$2" ] || git clone "https://github.com/smallwat3r/$1.git" "$2"; }

# The Emacs daemon: emacs.service on Linux, brew services on macOS
emacs_service() {
  if [ "$DISTRO" = macos ]; then
    brew services "$1" emacs-plus@31 >/dev/null 2>&1 || true
  else
    systemctl --user "$1" emacs.service 2>/dev/null || true
  fi
}

install_emacs() {
  step 'Installing Emacs config'
  clone emacs ~/.config/smallwat3r-emacs
  # make stow starts the Emacs daemon, so an Emacs may already have started
  # and created an empty ~/.emacs.d by the time we get here. Testing -e
  # alone reads that as "already set up" and skips the symlink, which
  # leaves Emacs running against an empty config, so clear it out first.
  # Debian's native-comp Emacs also writes eln-cache there on startup,
  # which is only a compile cache, so stop the service and drop it too.
  if [ -d ~/.emacs.d ] && [ ! -L ~/.emacs.d ]; then
    emacs_service stop
    rm -rf ~/.emacs.d/eln-cache
  fi
  if [ -d ~/.emacs.d ] && [ ! -L ~/.emacs.d ] && ! rmdir ~/.emacs.d 2>/dev/null; then
    warn "$HOME/.emacs.d exists and is not empty, leaving it alone"
    return 0
  fi
  if [ ! -e ~/.emacs.d ] && [ ! -L ~/.emacs.d ]; then
    ln -s ~/.config/smallwat3r-emacs ~/.emacs.d
    emacs_service restart
  fi
  # Packages are installed by elpaca on first start, the daemon is
  # enabled by make stow and does that on next login
}

install_claude_airlock() {
  step 'Installing claude-airlock'
  # Its bin/ is on PATH through environment.d/10-path.conf and .zshenv,
  # not symlinked, claude-airlock finds its Dockerfile relative to itself.
  # The image is built on the first claude-airlock run.
  clone claude-airlock ~/code/claude-airlock
  # On Linux what is on PATH is a second clone, never opened in a session,
  # that airlock-dashboard.service runs the dashboard from too. make stow
  # enabled it before the clone was there, it starts on next login
  [ "$DISTRO" = macos ] || clone claude-airlock ~/.local/share/claude-airlock
}

# Written here rather than stowed, as it holds the machine's name on the
# tailnet. The launcher refuses the DASHBOARD_ settings from the
# environment, so they cannot go in .zshenv and environment.d. Appended, as
# the runtime may be there already (README.org, gVisor).
configure_claude_airlock() {
  local config="$HOME/.config/claude-airlock/config" tailscale=tailscale name
  grep -q '^CLAUDE_AIRLOCK_DASHBOARD_URL=' "$config" 2>/dev/null && return
  step 'Configuring claude-airlock'
  [ "$DISTRO" = macos ] && tailscale=/Applications/Tailscale.app/Contents/MacOS/Tailscale
  name=$("$tailscale" status --json 2>/dev/null |
    jq -r '.Self.DNSName // "" | rtrimstr(".")') || name=
  if [ -z "$name" ]; then
    warn 'Not on the tailnet yet, run this again once it is'
    return 0
  fi
  mkdir -p "${config%/*}"
  cat >> "$config" <<EOF
# Read-only in every session, the host's skills point at this kit
CLAUDE_AIRLOCK_PROTECT=~/claude-shared/ux-ui-agent-skills
# Where other machines reach the dashboard, through tailscale serve
CLAUDE_AIRLOCK_DASHBOARD_URL=https://$name
# From the dashboard, type into the sessions, start new ones and browse
# the code of the projects
CLAUDE_AIRLOCK_DASHBOARD_TERMINAL=1
CLAUDE_AIRLOCK_DASHBOARD_START=1
CLAUDE_AIRLOCK_DASHBOARD_CODE=1
EOF
}

# Written here rather than stowed: claude-airlock mounts no file included by
# a git config in a directory a session was given, such as this repository,
# so the include in the stowed config is skipped there and commits would
# get the personal identity. Only on a machine with a work config, run this
# again once it is there.
configure_git_work() {
  [ -e ~/work/.gitconfig ] || return 0
  [ -e ~/.gitconfig ] && return
  step 'Including the work git config'
  cat > ~/.gitconfig <<'EOF'
# Not a link into the dotfiles, claude-airlock would not follow the include
[includeIf "gitdir:~/work/"]
	path = ~/work/.gitconfig
EOF
}

install_firefox_wm() {
  step 'Installing firefox-wm'
  clone firefox-wm ~/code/firefox-wm
  # firefox-wm links into the default profile, which only exists once
  # Firefox has been started at least once
  local firefox=firefox
  [ "$DISTRO" = macos ] && firefox=/Applications/Firefox.app/Contents/MacOS/firefox
  ( . "$HOME/code/firefox-wm/scripts/ff-launcher-lib.sh" && ff_root_dir ) >/dev/null 2>&1 || \
    "$firefox" --headless --screenshot /dev/null about:blank >/dev/null 2>&1 || true
  make -C ~/code/firefox-wm install
}

install_qmk() {
  step 'Installing QMK'
  if [ "$DISTRO" = macos ]; then
    # The qmk formula (packages/Brewfile) brings the toolchains, macOS needs no
    # udev rules
    [ -d ~/qmk_firmware ] || qmk setup -y
    return
  fi
  # The toolchains (arm-none-eabi-*, avr-*, dfu-*) come from
  # packages/dnf.txt, the CLI itself is only on PyPI. It installs under
  # ~/.local/lib/python3.X, so re-run this after a Fedora upgrade bumps
  # the system Python or `qmk` dies with "No module named 'qmk_cli'".
  if [ "$DISTRO" = debian ]; then
    # Debian marks the system Python as externally managed (PEP 668)
    pipx install qmk || pipx upgrade qmk
    export PATH="$HOME/.local/bin:$PATH"
  else
    python3 -m pip install --user --upgrade qmk
  fi
  # Clones ~/qmk_firmware, syncs its submodules and runs qmk doctor.
  # Skip it once the clone exists, re-running would reset it. It only
  # warns about the udev rules, so install them ourselves, they let
  # `qmk flash` reach the boards without sudo. Since 0.32.12 the rules
  # live in the qmk/qmk_udev repo, not in the tree: the script fetches
  # the latest release, drops them in /etc/udev/rules.d and reloads udev.
  [ -d ~/qmk_firmware ] || qmk setup -y
  sh ~/qmk_firmware/util/install_udev.sh
}

if [ "$DISTRO" = termux ]; then
  install_packages
  stow_dotfiles
  step 'Setting zsh as the shell'
  chsh -s zsh
  step 'Done'
  echo 'Close this session and open a new one, it starts in tmux'
  exit
fi

if [ "$DISTRO" = macos ]; then
  install_homebrew
  install_packages
  install_fonts
  stow_dotfiles
  configure_macos
else
  enable_repos
  install_packages
  install_fonts
  # Before the services, for them to start with the system files it installs,
  # such as the drop-in of tailscaled
  stow_dotfiles
  enable_services
  set_login_shell
fi
install_emacs
install_claude_airlock
configure_claude_airlock
configure_git_work
install_firefox_wm
install_qmk

step 'Done'
if [ "$DISTRO" = macos ]; then
  cat <<'EOF'
macOS:
  - copy the MonacoB font into ~/Library/Fonts
  - allow AeroSpace in System Settings -> Privacy & Security ->
    Accessibility, then log out and back in (menu bar, one space
    across the displays)
  - System Settings -> Keyboard -> Keyboard Shortcuts -> Modifier Keys:
    Caps Lock to Control, and on an external PC keyboard swap Option
    and Command, so that its Super key is the AeroSpace modifier
  - open Docker Desktop, Tailscale and IVPN once to set them up
  - the first launcher, screenshot or window placement asks to let
    AeroSpace control System Events, allow it

EOF
fi
if [ "$DISTRO" = debian ]; then
  cat <<'EOF'
Debian / Raspberry Pi OS:
  - copy the MonacoB font into ~/.local/share/fonts and run fc-cache -f
  - pick "Sway (dotfiles)" at the login screen, or make it the default by
    setting user-session and autologin-session to sway-session in
    /etc/lightdm/lightdm.conf
  - the Fedora-only packages listed at the top of packages/apt.txt and
    the flatpaks Flathub does not build for this architecture are not
    installed

EOF
fi
cat <<'EOF'
Remaining manual steps:
  - log out and back in for the new groups and the login shell to apply (Linux)
  - yubikey-pam-setup      register the YubiKey for sudo and login (Linux)
  - tailscale up           join the tailnet
  - make bootstrap         again once on the tailnet, writes the claude-airlock config,
                           then log out and back in
  - sudo tailscale serve --bg 29480
                           serve the dashboard at that address
  - git clone https://nas.ts.smallwat3r.com/git/smallwat3r/notes.git ~/notes
                           after the tailnet and a token from `make forgejo-token`
                           in the homelab repo, notes-sync does nothing until then
  - git -C ~/notes pull    once, paste the token from `pass show git/nas.ts.smallwat3r.com`,
                           git stores it in ~/.config/git/credentials-nas for the timer
  - git clone https://nas.ts.smallwat3r.com/git/smallwat3r/password-store.git ~/.password-store
                           pass entries, needs the gpg key first
  - rbw login              Bitwarden CLI, used by the launcher
  - keybase login
  - WEB_EXT_API_KEY=... WEB_EXT_API_SECRET=... make -C ~/code/firefox-wm install
                           install the Tabs to Windows extension from AMO
EOF
