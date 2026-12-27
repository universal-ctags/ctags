#!/bin/sh
set -eu

CTAGS=$1

# The input is valid in all the languages.
for lang in Java C# D; do
	tags=$("$CTAGS" --quiet --options=NONE --language-force="$lang" -o - input.java)
	printf '%s\n' "$tags" | grep -q '^After[[:space:]]'
	printf '%s\n' "$lang: the default limit allows the whole file to be parsed"

	output=$("$CTAGS" --options=NONE --language-force="$lang" --stack-limit=1 \
		--totals -o - input.java 2>&1)
	printf '%s\n' "$output" | grep -Fq 'call stack exceeds the limit (1) during processing input: input.java'
	printf '%s\n' "$output" | grep -q '^Observed peak stack usage: [1-9][0-9]* bytes .* in input\.java$'
	if printf '%s\n' "$output" | grep -q '^After[[:space:]]'; then
		exit 1
	fi
	printf '%s\n' "$lang: the low limit stops parsing and reports the observed stack usage"
done
