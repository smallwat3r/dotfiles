#!/usr/bin/env bats
# The steps of bootstrap.sh that have to survive a failure

load helper

# Run functions of bootstrap.sh, by a script read on stdin. sudo runs apt-get and
# systemctl from the stand-ins, and usermod is only printed.
steps() {
  stub sudo <<< '[ "$1" = usermod ] && echo "$*" || "$@"'
  {
    echo 'set -euo pipefail'
    echo 'step() { :; }; warn() { echo "warning: $1"; }'
    cat
  } > steps
  bash steps
}

@test "enable_repos_debian: gets the keyring again after a failed download" {
  stub apt-get <<< ':'
  stub curl <<'EOS'
[ ! -e offline ] || exit 22
while [ $# -gt 0 ]; do [ "$1" = -o ] && exec > "$2"; shift; done
echo content
EOS
  mkdir etc
  keyring() {
    {
      echo VERSION_CODENAME=trixie
      bootstrap_function enable_repos_debian |
        sed "s#/usr/share/keyrings#$PWD/etc#; s#/etc/apt/sources.list.d#$PWD/etc#"
      echo enable_repos_debian
    } | steps
  }
  touch offline
  run ! keyring
  rm offline
  run -0 keyring
  [ "$(cat etc/tailscale-archive-keyring.gpg)" = content ]
}

@test "enable_services: goes on without a service or a group" {
  stub systemctl <<< '[ "$3" != gone ] && echo "enabled $3"'
  run -0 steps <<EOS
SERVICES=(gone docker) GROUPS_=(no-such-group $(id -gn)) USER=me
$(bootstrap_function enable_services)
enable_services
EOS
  [[ $output == *'could not enable gone'*'enabled docker'* ]]
  [[ $output == *'no group no-such-group'*"usermod -aG $(id -gn) me"* ]]
}
