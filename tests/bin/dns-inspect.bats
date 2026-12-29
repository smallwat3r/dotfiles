#!/usr/bin/env bats

load ../helper

# A resolver that knows the servers of example.com, and that www is an alias
setup() {
  common_setup
  stub ping 'echo pong'
  stub dig <<'EOS'
case "$*" in
  '@8.8.8.8 example.com ns '*) printf 'example.com. 60 IN NS ns%d.example.com.\n' 1 2 ;;
  '@8.8.8.8 www.example.com ns '*)
    printf '%s\n' 'www.example.com. 60 IN CNAME cdn.net.' 'cdn.net. 60 IN NS ns.cdn.net.' ;;
  '@8.8.8.8 '*) echo ';; no answer' ;;
  *) echo "asked: $1 $2 $3" ;;
esac
EOS
}

@test "dns-inspect: asks a server of the domain for each type" {
  run -0 "$BIN/dns-inspect" example.com
  assert_output --partial 'asked: @ns1.example.com. example.com A
asked: @ns1.example.com. example.com AAAA'
  assert_output --partial pong
}

@test "dns-inspect: asks a server of the parent for a subdomain, an alias too" {
  local name
  for name in www.example.com a.b.example.com; do
    run -0 "$BIN/dns-inspect" "$name"
    assert_output --partial "asked: @ns1.example.com. $name A"
  done
}

@test "dns-inspect: asks the default resolver without a server" {
  run -0 "$BIN/dns-inspect" host.lan
  assert_output --partial 'No nameserver found, asking the default resolver
asked: host.lan A'
}
