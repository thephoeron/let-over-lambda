#!/bin/bash
# CLISP: its last release, 2.49, dates from 2010 and its development
# continues in Git without releases, so this uses Ubuntu's package, which
# Debian builds from a recent Git snapshot.
source "$(dirname "$0")/lib.sh"
apt_install clisp
make_runner clisp -norc -on-error exit FILE
note "CLISP $(dpkg-query -W -f='${Version}' clisp) (Ubuntu 24.04 package)"
