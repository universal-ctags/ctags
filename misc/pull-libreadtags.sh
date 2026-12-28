#!/bin/sh

# Update to the latest libreadtags
#
# Copyright (C) 2020 Universal Ctags Team
# License: GPL 2 or later
#
# Maintenance checklist after running this script:
#   1. If libreadtags/man/tags.5.rst.in changed, regenerate and commit
#      docs/man/tags.5.rst (ReadTheDocs source, checked by make check-genfile):
#        make -C man ../docs/man/tags.5.rst
#      (man/tags.5.in is gitignored and regenerated at build time.)
#   2. If new .c or .h source files were added under libreadtags/, update
#      source.mak accordingly.
#   3. Run tests and verify integration with readtags and roundtrip:
#        make tmain
#        make roundtrip
#      If readtags/libreadtags behavior or API changed, also check
#      extra-cmds/readtags-cmd.c and misc/roundtrip.

cd $(git rev-parse --show-toplevel)
git subtree pull --prefix libreadtags https://github.com/universal-ctags/libreadtags.git master --squash
