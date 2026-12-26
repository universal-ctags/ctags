#!/bin/sh
set -eu

CTAGS=$1

tags=$("$CTAGS" --quiet --options=NONE --language-force=PHP -o - input.php)
printf '%s\n' "$tags" | grep -q '^after[[:space:]]'
printf '%s\n' 'the default limit allows the whole file to be parsed'

output=$("$CTAGS" --options=NONE --language-force=PHP --stack-limit=1 \
	--totals -o - input.php 2>&1)
printf '%s\n' "$output" | grep -Fq 'call stack exceeds the limit (1) during processing input: input.php'
printf '%s\n' "$output" | grep -q '^Observed peak stack usage: [1-9][0-9]* bytes .* in input\.php$'
if printf '%s\n' "$output" | grep -q '^after[[:space:]]'; then
	exit 1
fi
printf '%s\n' 'the low limit stops parsing and reports the observed stack usage'
