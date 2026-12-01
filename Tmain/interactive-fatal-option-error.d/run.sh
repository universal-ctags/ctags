# Copyright: 2026 Masatake YAMATO
# License: GPL-2

CTAGS=$1
. ../utils.sh

is_feature_available ${CTAGS} interactive

# It seems that the output format is slightly different between libjansson versions
s()
{
	sed -e s/':"'/': "'/g | jdropver
}

run_case()
{
	echo "# $*"
	out=$("${CTAGS}" --quiet --options=NONE --_interactive "$@" < /dev/null)
	status=$?
	printf '%s\n' "$out" | s
	echo "status: $status"
}

run_case --_xformat=%-
run_case --unknown-option
