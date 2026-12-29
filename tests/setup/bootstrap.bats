#!/usr/bin/env bats
# The steps of bootstrap.sh, each run on its own

load ../helper

# Its functions and constants, without the part that runs them all
setup() {
  common_setup
  mkdir etc
  {
    echo 'set -euo pipefail'
    with_path "$ROOT/bootstrap.sh" \
      /usr/share/keyrings "$PWD/etc" /etc/apt/sources.list.d "$PWD/etc" \
      /usr/bin/zsh "$PWD/bin/zsh" |
      awk '
        /^[a-z_]+\(\) \{.*\}$/ || /^[A-Z][A-Z0-9_]*=[^(]*$/ { print; next }
        /^[a-z_]+\(\) \{$/ { inside = 1 }
        inside
        /^\}$/ { inside = 0 }'
  } > functions
  export DISTRO=fedora USER=me
  # Root runs the other stubs
  stub sudo '"$@"'
}

# Usage: bootstrap code
bootstrap() { bash -c ". ./functions; $1"; }

@test "manifest: leaves out the comments and the descriptions" {
  printf '%s\n' '# a comment' 'git  Version control' '' '  # another' jq > list
  run -0 bootstrap 'manifest list'
  assert_output $'git\njq'
}

@test "enable_repos_debian: gets the keyring again after a failed download" {
  stub apt-get ':'
  stub curl <<'EOS'
[ ! -e offline ] || exit 22
while [ $# -gt 0 ]; do [ "$1" = -o ] && exec > "$2"; shift; done
echo content
EOS
  touch offline
  run -22 bootstrap 'VERSION_CODENAME=trixie; enable_repos_debian'
  assert_equal "$(ls etc)" ''
  rm offline
  bootstrap 'VERSION_CODENAME=trixie; enable_repos_debian'
  assert_equal "$(cat etc/tailscale-archive-keyring.gpg)" content
  # Kept from then on, only the list is downloaded again
  rm "$STUBS/curl.calls"
  bootstrap 'VERSION_CODENAME=trixie; enable_repos_debian'
  assert_equal "$(calls curl)" \
    '-fsSL https://pkgs.tailscale.com/stable/debian/trixie.tailscale-keyring.list'
}

@test "enable_services: goes on without a service or a group" {
  stub systemctl '[ "$3" != gone ]'
  stub usermod ':'
  stub getent '[ "$2" = docker ]'
  run -0 bootstrap 'SERVICES=(gone docker) GROUPS_=(vboxusers docker); enable_services'
  assert_output --partial 'could not enable gone'
  assert_output --partial 'there is no group vboxusers'
  assert_equal "$(calls systemctl | tail -n 1)" 'enable --now docker'
  assert_equal "$(calls usermod)" '-aG docker me'
}

@test "set_login_shell: sets zsh, unless it is the shell already" {
  stub usermod ':'
  stub getent 'echo "me:x:1000:1000::/home/me:$(cat shell)"'
  echo /bin/bash > shell
  run -0 bootstrap set_login_shell
  assert_output --partial 'keeping the login shell'
  assert_equal "$(calls usermod)" ''

  mkdir bin && touch bin/zsh && chmod +x bin/zsh
  bootstrap set_login_shell
  assert_equal "$(calls usermod)" "--shell $PWD/bin/zsh me"
  echo /bin/zsh > shell
  bootstrap set_login_shell
  assert_equal "$(calls usermod | wc -l)" 1
}

@test "install_flatpaks: skips what is not built for the machine" {
  mkdir packages
  printf 'org.a.App  First\norg.b.App  Second\n' > packages/flatpak.txt
  stub flatpak <<'EOS'
case "$*" in
  'remote-info flathub org.a.App') exit 1 ;;
  --default-arch) echo aarch64 ;;
esac
EOS
  run -0 bootstrap install_flatpaks
  assert_output --partial 'org.a.App is not available for aarch64'
  calls flatpak | grep -x 'install -y flathub org.b.App'
}

# An fzf release, downloaded by a stub of curl
fzf_release() {
  printf '#!/bin/sh\necho "0.0.1 (test)"\n' > fzf
  chmod +x fzf
  tar -czf release.tar.gz fzf
  stub uname 'echo x86_64'
  stub curl 'while [ "$1" != -o ]; do shift; done; cp release.tar.gz "$2"'
  sum=$(sha256sum release.tar.gz | cut -d' ' -f1)
}

@test "install_fzf: installs the release once" {
  fzf_release
  local step="FZF_VERSION=0.0.1 FZF_SHA256_AMD64=$sum; install_fzf"
  bootstrap "$step"
  assert_equal "$("$HOME/.local/bin/fzf")" '0.0.1 (test)'
  bootstrap "$step"
  assert_equal "$(calls curl | wc -l)" 1
}

@test "install_fzf: installs nothing with another checksum" {
  fzf_release
  run ! bootstrap 'FZF_VERSION=0.0.1; install_fzf'
  assert_output --partial 'FAILED'
  [ ! -e "$HOME/.local/bin/fzf" ]
}

@test "install_emacs: replaces the empty directory of an Emacs started before" {
  mkdir -p "$HOME/.config/smallwat3r-emacs" "$HOME/.emacs.d/eln-cache/x"
  stub systemctl ':'
  bootstrap install_emacs
  assert_equal "$(readlink "$HOME/.emacs.d")" "$HOME/.config/smallwat3r-emacs"
  assert_equal "$(calls systemctl)" '--user stop emacs.service
--user restart emacs.service'
}

@test "install_emacs: leaves a config that is there alone" {
  mkdir -p "$HOME/.config/smallwat3r-emacs" "$HOME/.emacs.d"
  echo mine > "$HOME/.emacs.d/init.el"
  stub systemctl ':'
  run -0 bootstrap install_emacs
  assert_output --partial 'is not empty, leaving it alone'
  assert_equal "$(cat "$HOME/.emacs.d/init.el")" mine
}

@test "configure_claude_airlock: writes the address once on the tailnet" {
  local config=$HOME/.config/claude-airlock/config
  stub tailscale 'exit 1'
  run -0 bootstrap configure_claude_airlock
  assert_output --partial 'Not on the tailnet yet'
  [ ! -e "$config" ]

  mkdir -p "${config%/*}" && echo 'CLAUDE_AIRLOCK_RUNTIME=runsc' > "$config"
  stub tailscale "echo '{\"Self\": {\"DNSName\": \"laptop.example.ts.net.\"}}'"
  bootstrap 'configure_claude_airlock; configure_claude_airlock'
  assert_equal "$(head -n 1 "$config")" 'CLAUDE_AIRLOCK_RUNTIME=runsc'
  assert_equal "$(grep DASHBOARD_URL "$config")" \
    'CLAUDE_AIRLOCK_DASHBOARD_URL=https://laptop.example.ts.net'
}

@test "configure_git_work: includes the work config where there is one" {
  bootstrap configure_git_work
  [ ! -e "$HOME/.gitconfig" ]
  mkdir "$HOME/work"
  git config --file "$HOME/work/.gitconfig" user.email me@work.example
  bootstrap configure_git_work
  git init -q "$HOME/work/repo"
  unset GIT_CONFIG_GLOBAL
  assert_equal "$(git -C "$HOME/work/repo" config user.email)" me@work.example
}
