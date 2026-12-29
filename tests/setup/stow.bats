#!/usr/bin/env bats
# make stow, unstow and dry-run, into another home and another root

load ../helper

setup() {
  command -v stow > /dev/null || skip 'needs stow'
  common_setup
  export HOME=$PWD/me SYSTEM=$PWD/system
  mkdir "$HOME"
  stub systemctl ':'
  stub emacsclient ':'
  stub selinuxenabled ':'
  # What it installs goes to $SYSTEM, and it removes nothing
  stub sudo <<'EOS'
case $1 in
  install) install -D -m "$8" "$9" "$SYSTEM${10}" ;;
  systemctl) "$@" ;;
esac
EOS
  stub uname "case \$1 in -s) echo Linux ;; -o) echo GNU/Linux ;; -r) echo 6.1 ;; esac"
}

# What make says is in make.log
in_repo() {
  env -u MAKEFLAGS make -C "$ROOT" "$@" &> make.log || { grep -v '^LINK\|^MKDIR' make.log >&2; return 1; }
}

# Usage: assert_links file...
assert_links() { diff <(printf '%s\n' "$@" | sort) <(links); }

# The files of a directory of the repository, relative to it
files_of() { git -C "$ROOT/$1" ls-files; }

# The links, but for those of the files this machine has and git ignores
links() {
  find "$HOME" -type l -printf '%P\n' |
    grep -vxFf <(git -C "$ROOT/home" ls-files --others) | sort
}

@test "make stow: links every file, in directories of their own" {
  in_repo stow
  assert_links "$(files_of home)"
  local file
  while read -r file; do
    [ "$HOME/$file" -ef "$ROOT/home/$file" ]
  done < <(links)
  assert_equal "$(stat -c %a "$HOME"/.{ssh,gnupg})" $'700\n700'
}

@test "make stow: runs again, and drops the link of a file that is gone" {
  in_repo stow
  ln -s "$(realpath --relative-to="$HOME/.local/bin" "$ROOT")/home/.local/bin/gone" "$HOME/.local/bin/gone"
  echo mine > "$HOME/.ssh/id_ed25519"
  in_repo stow
  assert_links "$(files_of home)"
  assert_equal "$(cat "$HOME/.ssh/id_ed25519")" mine
}

@test "make stow: replaces no file of the user" {
  echo mine > "$HOME/.zshrc"
  run ! in_repo stow
  assert_equal "$(cat "$HOME/.zshrc")" mine
}

@test "make stow: copies the system files, then has systemd read them" {
  in_repo stow
  assert_equal "$(cd "$SYSTEM" && find . -type f | sort)" "$(files_of root | sed 's,^,./,')"
  assert_equal "$(find "$SYSTEM" -type f -perm 755 -printf '%f\n')" 50-wifi-5ghz
  assert_equal "$(find "$SYSTEM" -type f ! -perm 755 ! -perm 644)" ''
  assert_equal "$(calls sudo | cut -d' ' -f1 | uniq)" $'install\nrestorecon\nsystemctl'
  calls sudo | grep -x 'systemctl daemon-reload'
}

@test "make unstow: leaves no link" {
  in_repo stow
  in_repo unstow
  assert_equal "$(find "$HOME" -type l)" ''
  local file
  while read -r file; do
    calls sudo | grep "^rm -f .*/$file\b"
  done < <(files_of root)
}

@test "make dry-run: changes nothing" {
  in_repo dry-run
  grep '^LINK: .zshrc' make.log
  assert_equal "$(find "$HOME" -mindepth 1)" ''
  assert_equal "$(calls sudo)" ''
}

@test "make stow: links only zsh, tmux and ssh in Termux" {
  stub uname "case \$1 in -s) echo Linux ;; -o) echo Android ;; -r) echo 6.1 ;; esac"
  stub termux-reload-settings ':'
  in_repo stow
  assert_links "$({
    files_of home | grep -E '^(\.ssh/|\.zsh(env|rc)$|\.config/tmux/|\.zsh/core/)'
    files_of home | grep -E '^\.zsh/tools/.*-(syntax-highlighting|ssh|tmux)\.zsh$'
    files_of home | grep '^\.zsh/functions/' | grep -vE '/(local-ip|o)$'
    files_of termux | grep '^\.zsh/'
  })"
  # Termux ignores a link there
  assert_equal "$(find "$HOME/.termux" -type f -printf '%f %m\n' | sort)" \
    $'colors.properties 600\ntermux.properties 600'
  assert_equal "$(calls sudo)$(calls systemctl)" ''
}
