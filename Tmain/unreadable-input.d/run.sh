#!/bin/sh

# Copyright: 2020 Masatake YAMATO
# License: GPL-2

CTAGS=$1
TMPDIR_U=/tmp/u-ctags-$$
INPUT0=${TMPDIR_U}/input-0.c
STDERR=${TMPDIR_U}.stderr

. ../utils.sh

if ! type pidof > /dev/null 2>&1; then
	# pidof is needed to find auditd.
	skip "pidof command is not available"
fi

if ! pidof auditd > /dev/null 2>&1; then
	# sudo expects auditd is running.
	skip "auditd is not running"
fi

if [ $(id -u) = 0 ] && ! sudo -u '#1' $CTAGS --version > /dev/null; then
	skip "sudo needed in this test case doesn't work expectedly on this platform (execution)"
fi

cleanup()
{
	rm -f "${INPUT0}" "${STDERR}"
	[ -d "${INPUT0%/*}" ] && rmdir "${INPUT0%/*}"
}

trap cleanup EXIT

mkdir -p ${INPUT0%/*}
echo "int v0;" > ${INPUT0}
chmod a-r ${INPUT0}

if [ $(id -u) = 0 ] && sudo -u '#1' cat ${INPUT0} > /dev/null 2>&1; then
	skip "sudo needed in this test case doesn't work expectedly on this platform (file reading)"
elif [ $(id -u) != 0 ] && cat ${INPUT0} > /dev/null 2>&1; then
	skip "chmod a-r doesn't work expectedly on this platform"
fi


{
	echo ${INPUT0}
	echo input-1.c
} | {
	if [ $(id -u) = 0 ]; then
		# The root can read a file even we did "chmod a-r".
		sudo -u '#1' $CTAGS --quiet --options=NONE -L - -o -
	else
		$CTAGS --quiet --options=NONE -L - -o -
	fi
} 2> "${STDERR}"
r=$?
sed -e "s|${TMPDIR_U}|/tmp/u-ctags|g" < "${STDERR}" 1>&2
exit $r
