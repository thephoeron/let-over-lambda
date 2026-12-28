#!/bin/bash
# Clasp: the Clasp developers' nightly Ubuntu 24.04 (noble) package, from
# their signed apt repository.  Clasp's GitHub releases have no binaries,
# and the nightly is the only binary build they publish.
source "$(dirname "$0")/lib.sh"
KEYRING=/etc/apt/keyrings/thirdlaw.gpg
fetch https://www.thirdlaw.tech/pkg/key.gpg thirdlaw.asc
gpg --show-keys --with-fingerprint thirdlaw.asc
sudo mkdir -p /etc/apt/keyrings
gpg --dearmor < thirdlaw.asc | sudo tee "$KEYRING" > /dev/null
echo "deb [signed-by=$KEYRING] https://www.thirdlaw.tech/pkg/noble/ ./" | sudo tee /etc/apt/sources.list.d/clasp.list
apt_install clasp-cl
dpkg -L clasp-cl | grep '/bin/' || true
make_runner clasp --norc --non-interactive --load FILE
note "Clasp $(dpkg-query -W -f='${Version}' clasp-cl) (Clasp developers' nightly Ubuntu 24.04 package)"
