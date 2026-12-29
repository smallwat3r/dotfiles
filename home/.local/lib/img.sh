# shellcheck shell=bash
# Shared helpers for the img-* scripts
# Source this file: . "${HOME}/.local/lib/img.sh"

format_size() { numfmt --to=iec "$1"; }

filesize() { stat -c%s "$1"; }

# How much smaller the new size is, in percent
# Usage: reduction old new
reduction() {
    awk -v old="$1" -v new="$2" 'BEGIN { printf "%.0f", old ? (1 - new / old) * 100 : 0 }'
}
