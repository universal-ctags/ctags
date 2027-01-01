# Copyright: 2026 Masatake YAMATO
# License: GPL-2

CTAGS="$1"

. ../utils.sh

exit_if_win32 "$CTAGS"
is_feature_available "$CTAGS" wildcards

case "$CTAGS" in
	/* | [A-Za-z]:[\\/]*) ;;
	*) CTAGS="$PWD/$CTAGS" ;;
esac

abs=$(cd input.d && pwd)

echo "# relative"
(cd input.d && "$CTAGS" --quiet --options=NONE --sort=yes -o - -R \
	--exclude=dir1/dir2/common .)

echo "# absolute"
"$CTAGS" --quiet --options=NONE --sort=yes -o - -R \
	--exclude="$abs/dir1/dir2/common" "$abs" |
	sed "s|$abs|<ABS>|g"

echo "# basename"
(cd input.d && "$CTAGS" --quiet --options=NONE --sort=yes -o - -R \
	--exclude=common .)

echo "# leading-wildcard"
(cd input.d && "$CTAGS" --quiet --options=NONE --sort=yes -o - -R \
	--exclude='*dir1/dir2/common' .)
