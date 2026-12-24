#!/bin/sh

CTAGS=$1

for language in CTagsSelfTest V JavaScript; do
	description=$("$CTAGS" --quiet --options=NONE --describe-language="$language") || exit 1
	printf '%s: ' "$language"
	printf '%s\n' "$description" | grep '^stack guard:' || exit 1
done
