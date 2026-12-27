#!/bin/bash
# Clozure CL: the Linux x86 release archive from GitHub.
source "$(dirname "$0")/lib.sh"
V=1.14
SHA=96fff67c53b56dc67acc06e92ff1774b73401564650669c95e7c63f1200a4f5d
fetch "https://github.com/Clozure/ccl/releases/download/v$V/ccl-$V-linuxx86.tar.gz" ccl.tar.gz
check_sha ccl.tar.gz "$SHA"
tar xzf ccl.tar.gz -C "$LISP_HOME"
make_runner "$LISP_HOME/ccl/lx86cl64" --no-init --batch --load FILE --eval '(ccl:quit 1)'
note "Clozure CL $V (GitHub release, tagged 2026-10-27)"
