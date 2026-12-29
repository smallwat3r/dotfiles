#!/usr/bin/env bats

load ../helper

# An AeroSpace that keeps its windows in a file, as "id workspace layout app"
# lines, with the workspace in sight and the id of the focused window in others
setup() {
  common_setup
  CTL=$ROOT/macos/.local/bin/aerospace-ctl
  STATE=$HOME/.cache/aerospace-ctl
  stub sketchybar 'exit 1'
  stub aerospace <<'EOS'
cd "$BATS_TEST_TMPDIR"
focused=$(cat focused) workspace=$(cat workspace) all=$*
exists() { grep -q "^$1 " windows; }
edit() { sed "$1" windows > edited && mv edited windows; }
case $1 in
  list-windows)
    case $all in
      *--focused*) set -- "$focused" . ;;
      *'--workspace focused'*) set -- . "$workspace" ;;
      *'--workspace scratchpad'*) set -- . scratchpad ;;
      *) set -- . . ;;
    esac
    awk -v format="${all##*--format }" -v id="$1" -v ws="$2" '
      (id == "." || $1 == id) && (ws == "." || $2 == ws) {
        line = format
        gsub(/%[{]tab}/, "\t", line)
        gsub(/%[{]window-id}/, $1, line)
        gsub(/%[{]workspace}/, $2, line)
        gsub(/%[{]window-layout}/, $3, line)
        print line
      }' windows
    ;;
  list-workspaces)
    case $all in *--focused*) echo "$workspace" ;; *) cut -d' ' -f2 windows | sort -u ;; esac ;;
  focus) exists "$3" && echo "$3" > focused ;;
  layout) edit "s/^\($3 [^ ]*\) .*/\1 $4/" ;;
  move-node-to-workspace) edit "s/^$3 [^ ]*/$3 $4/" ;;
  workspace) paste -sd' ' - >> stdin ;;
esac
EOS
  echo 1 > workspace
  windows 1 '10 1 tiles' '11 1 floating' '12 2 tiles'
}

# Usage: windows focused-index line...
windows() {
  printf '%s\n' "${@:2}" > windows
  sed -n "$1{s/ .*//;p;}" windows > focused
}

@test "aerospace-ctl: a mark names one window, and a window has one mark" {
  "$CTL" mark a
  "$CTL" mark b
  echo 12 > focused
  "$CTL" goto a
  assert_equal "$(cat focused)" 12
  "$CTL" goto b
  assert_equal "$(cat focused)" 10
  "$CTL" unmark
  assert_equal "$(ls "$STATE/marks")" ''
}

@test "aerospace-ctl: forgets the mark of a window that is gone" {
  "$CTL" mark a
  windows 1 '12 2 tiles'
  "$CTL" goto a
  assert_equal "$(ls "$STATE/marks")" ''
}

@test "aerospace-ctl: takes no path for a mark" {
  local mark
  for mark in ../x a/b '' .; do
    run -2 "$CTL" mark "$mark"
    assert_output --partial 'aerospace-ctl mark X'
  done
}

@test "aerospace-ctl: focuses the urgent windows, the latest first" {
  AEROSPACE_WINDOW_ID=11 "$CTL" detected --urgent
  touch -t 200001010000 "$STATE/urgent/11"
  AEROSPACE_WINDOW_ID=12 "$CTL" detected --urgent --mark m
  assert_equal "$("$CTL" urgent)" $'12\n11'
  "$CTL" focus-urgent
  assert_equal "$(cat focused)" 12
  "$CTL" focus-urgent
  assert_equal "$(cat focused)" 11
  "$CTL" focus-urgent
  assert_equal "$("$CTL" urgent)" ''
}

@test "aerospace-ctl: a window that has the focus is not urgent" {
  AEROSPACE_WINDOW_ID=10 "$CTL" detected --urgent
  assert_equal "$("$CTL" urgent)" ''
  AEROSPACE_WINDOW_ID=11 "$CTL" detected --urgent
  AEROSPACE_WINDOW_ID=11 "$CTL" focus-changed
  assert_equal "$("$CTL" urgent)" ''
}

@test "aerospace-ctl: shows the windows of the scratchpad in turn" {
  "$CTL" scratchpad move
  echo 11 > focused
  "$CTL" scratchpad move
  assert_equal "$(cat windows)" $'10 scratchpad floating\n11 scratchpad floating\n12 2 tiles'
  "$CTL" scratchpad show
  assert_equal "$(head -n 1 windows) $(cat focused)" '10 1 floating 10'
  "$CTL" scratchpad show
  assert_equal "$(head -n 1 windows)" '10 scratchpad floating'
  "$CTL" scratchpad show
  assert_equal "$(sed -n 2p windows) $(cat focused)" '11 1 floating 11'
}

@test "aerospace-ctl: toggles between the tiled and the floating windows" {
  "$CTL" focus-toggle
  assert_equal "$(cat focused)" 11
  "$CTL" focus-toggle
  assert_equal "$(cat focused)" 10
}

@test "aerospace-ctl: goes through the numbered workspaces in use" {
  windows 1 '1 10 tiles' '2 2 tiles' '3 scratchpad floating' '4 9 tiles'
  echo 3 > workspace
  "$CTL" workspace next
  assert_equal "$(cat stdin)" '2 3 9 10'
  calls aerospace | grep -x 'workspace --wrap-around --stdin next'
}

@test "aerospace-ctl: prints the height of the bar, 0 without one" {
  assert_equal "$("$CTL" bar-height)" 0
  stub sketchybar 'printf "{\n\t\"height\": 28,\n\t\"width\": 100\n}\n"'
  assert_equal "$("$CTL" bar-height)" 28
}
