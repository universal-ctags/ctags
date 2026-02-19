#!/bin/sh
set -eu

CTAGS=$1

. ../utils.sh

exit_if_win32 "$CTAGS"

reported_limit()
{
	description=$("$CTAGS" --quiet --options=NONE "$@" --help) || return 1
	printf '%s\n' "$description" |
		sed -n '/^  --stack-limit=/ { n; s/.*\[\([0-9][0-9]*\)\]\.$/\1/p; }'
}

default_limit=$(reported_limit)
case "$default_limit" in
	''|*[!0-9]*) exit 1 ;;
esac

test "$(reported_limit --stack-limit=1)" = 1
test "$(reported_limit --stack-limit=1 --stack-limit=0)" = "$default_limit"
printf '%s\n' 'zero restores the default'

above_limit=$((default_limit + 1))
warning=$(reported_limit --stack-limit="$above_limit" 2>&1)
expected_warning="Warning: don't specify stack limit larger than default: $above_limit > $default_limit"
test "${warning#*: }" = "$(printf '%s\n%s' "$expected_warning" "$default_limit")"
printf '%s\n' 'a value above the default is capped with a warning'

if message=$(reported_limit --stack-limit=-1 2>&1); then
	exit 1
fi
test "${message#*: }" = 'Invalid stack limit: -1'
printf '%s\n' 'a negative value is rejected'
