#!/bin/sh
# Copyright: 2026 Alind Sharma
# License: GPL-2.0-or-later

CTAGS=$1
BUILDDIR=$2

. ../utils.sh
is_feature_available "$CTAGS" debug

normal=$BUILDDIR/normal.tmp
traced=$BUILDDIR/traced.tmp
log=$BUILDDIR/debug.tmp
trap 'rm -f "$normal" "$traced" "$log"' EXIT

# Enabling debug output must leave the tags written to stdout unchanged.
check_streams()
{
    level=$1
    shift
    "$CTAGS" --quiet --options=NONE --sort=no -o - "$@" > "$normal" || return 1
    "$CTAGS" --quiet --options=NONE --sort=no -d "$level" -o - "$@" > "$traced" 2> "$log" || return 1
    cmp "$normal" "$traced"
}

check_streams 255 --language-force=V input.v || exit 1
grep -Fq '<#enum:F#>' "$log" || exit 1

# Fields appended to the core tag trace belong to stderr too.
check_streams 2 --fields=+iafmt input.c input.php || exit 1
for field in '[file:]' '[typename:int]' '[inherits:ParentClass]' '[imp:abstract]' '[class:Child]' '[access:protected]'; do
    grep -Fq "$field" "$log" || exit 1
done
