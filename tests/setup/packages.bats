#!/usr/bin/env bats
# The package lists

load ../helper

setup() { common_setup; }

@test "packages: no list has a package twice" {
  local list
  for list in "$ROOT"/packages/*.txt; do
    assert_equal "${list##*/}: $(awk '!/^ *(#|$)/ { print $1 }' "$list" | sort | uniq -d)" \
      "${list##*/}: "
  done
  assert_equal "$(grep -E '^(brew|cask)' "$ROOT/packages/Brewfile" | sort | uniq -d)" ''
}
