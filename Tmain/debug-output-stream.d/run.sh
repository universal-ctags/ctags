#!/bin/sh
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
"$CTAGS" --quiet --options=NONE --sort=no --language-force=V -o - input.v > "$normal" || exit 1
"$CTAGS" --quiet --options=NONE --sort=no --language-force=V -d 255 -o - input.v > "$traced" 2> "$log" || exit 1
cmp "$normal" "$traced" &&
    grep -Fq '<#enum:F#>' "$log"
