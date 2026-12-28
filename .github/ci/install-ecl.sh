#!/bin/bash
# ECL: Ubuntu 24.04's package.  ECL publishes its releases as source
# archives only, with no Linux binaries, so the distribution's binary
# package is the most recent binary release there is.
source "$(dirname "$0")/lib.sh"
apt_install ecl
make_runner ecl --norc --load FILE --eval '(ext:quit 1)'
note "ECL $(dpkg-query -W -f='${Version}' ecl) (Ubuntu 24.04 package)"
