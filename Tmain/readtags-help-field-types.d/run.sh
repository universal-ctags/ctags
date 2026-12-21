#!/bin/sh

# Copyright: 2026 Bennett Payoyo
# License: GPL-2

READTAGS=$3
. ../utils.sh
skip_if_no_readtags "$READTAGS"

"$READTAGS" -H filter | awk '/^ *\$(inherits|roles):/ { print $1, $2, $3 }'
"$READTAGS" -H sorter | awk '/^ *&(inherits|roles):/ { print $1, $2, $3 }'

printf 'a\tsample\t1;"\troles:def,decl\nb\tsample\t2;"\tinherits:Base,MixIn\n' |
    "$READTAGS" -t - -F '(list $name " " (or $roles "missing") " " (or $inherits "missing") #t)' -l
