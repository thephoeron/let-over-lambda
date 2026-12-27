#!/bin/bash
# ABCL: the binary release from abcl.org, run on the runner's Java.
source "$(dirname "$0")/lib.sh"
V=1.9.2
SHA=24970976b3565ddf32a1e0b17c5034a9996df25404ec44f240505b01c68a37fe
fetch "https://abcl.org/releases/$V/abcl-bin-$V.tar.gz" abcl.tar.gz
check_sha abcl.tar.gz "$SHA"
tar tvzf abcl.tar.gz | sed -n 1,2p
tar xzf abcl.tar.gz -C "$LISP_HOME"
java -version 2>&1 | head -1
make_runner java -jar "$LISP_HOME/abcl-bin-$V/abcl.jar" --noinit --batch --load FILE
note "ABCL $V (abcl.org binary release)"
