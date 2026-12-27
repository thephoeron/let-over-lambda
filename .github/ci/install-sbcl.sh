#!/bin/bash
# SBCL: the x86-64 Linux binary from sbcl.org's download page, checked
# against the SHA-256 in that release's signed checksum list.
source "$(dirname "$0")/lib.sh"
V=2.6.11
TAR_SHA=3ab3d1e445674b19f312c040181f626427cb3f12418511bb933b966c01e830db
BASE=https://downloads.sourceforge.net/project/sbcl/sbcl/$V
fetch "$BASE/sbcl-$V-x86-64-linux-binary.tar.bz2" sbcl.tar.bz2
fetch "$BASE/sbcl-$V-crhodes.asc" sbcl-sums.asc
bunzip2 sbcl.tar.bz2
check_sha sbcl.tar "$TAR_SHA"
# The list is a signed PGP message; gpg prints it even without the key.
gpg --decrypt sbcl-sums.asc > sbcl-sums.txt 2> /dev/null || true
grep -q "$TAR_SHA" sbcl-sums.txt
tar xf sbcl.tar
(cd "sbcl-$V-x86-64-linux" && INSTALL_ROOT="$LISP_HOME/sbcl" sh install.sh > /dev/null)
make_runner env SBCL_HOME="$LISP_HOME/sbcl/lib/sbcl" "$LISP_HOME/sbcl/bin/sbcl" --dynamic-space-size 4GB --non-interactive --no-userinit --load FILE
note "SBCL $V (sbcl.org binary, released 2026-11-29)"
