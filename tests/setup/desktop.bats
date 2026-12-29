#!/usr/bin/env bats
# The configs of the desktop, for what breaks without a word

load ../helper

setup() { common_setup; }

# kanshi applies the first profile that has the outputs there are
@test "kanshi: no profile has the outputs of one before it" {
  run -0 awk '
    $1 == "profile" { name = $2; outputs = "" }
    $1 == "output" { outputs = outputs (match($0, /"[^"]*"/) ? substr($0, RSTART, RLENGTH) : $2) "\n" }
    $1 == "}" {
      if (outputs in seen) print name " is hidden by " seen[outputs]
      else seen[outputs] = name
    }
  ' "$ROOT/home/.config/kanshi/config"
  assert_output ''
}

# pkill -x compares with the 15 characters the kernel keeps of a name
@test "sway: finds the programs it restarts on a reload" {
  run -0 awk '$1 == "exec_always" && $2 == "$restart" && length($3) > 15 { print $3 }' \
    "$ROOT"/home/.config/sway/config.d/*.conf
  assert_output ''
}
