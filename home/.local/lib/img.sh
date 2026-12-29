# shellcheck shell=bash
# Shared helpers for the img-* scripts
# Source this file: . "${HOME}/.local/lib/img.sh"

# Without numfmt and stat, macOS has no numfmt and its stat takes other options

# As numfmt --to=iec, which rounds up
format_size() {
    awk -v n="$1" '
        function ceil(x) { return x > int(x) ? int(x) + 1 : x }
        function unit(i) { return i ? substr("KMGTP", i, 1) : "" }
        BEGIN {
            while (n >= 1024) { n /= 1024; i++ }
            if (i && ceil(n * 10) < 100) printf "%.1f%s", ceil(n * 10) / 10, unit(i)
            else if (ceil(n) == 1024) printf "1.0%s", unit(i + 1)
            else printf "%d%s", ceil(n), unit(i)
        }'
}

filesize() {
    local size
    size=$(wc -c < "$1") || return
    echo "$((size))"  # without the spaces macOS puts before it
}

# How much smaller the new size is, in percent
# Usage: reduction old new
reduction() {
    awk -v old="$1" -v new="$2" 'BEGIN { printf "%.0f", old ? (1 - new / old) * 100 : 0 }'
}
