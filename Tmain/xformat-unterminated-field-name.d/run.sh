# Copyright: 2026 Sagar Narayan
# License: GPL-2

CTAGS=$1

for fmt in '%{' '%{name' '%10{name'; do
	echo "# $fmt"
	${CTAGS} --quiet --options=NONE --_xformat="$fmt"
	echo "status: $?"
done
