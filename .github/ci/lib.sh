# .github/ci/lib.sh -- helpers shared by the install-*.sh scripts.
# Each install script installs one Lisp under $HOME/lisp/<name> (or from
# Ubuntu's packages) and writes /usr/local/bin/run-lisp, which loads one
# file in that Lisp with no init file and exits non-zero if the file
# returns instead of quitting.

set -euo pipefail

LISP_HOME="$HOME/lisp"
mkdir -p "$LISP_HOME"

# fetch URL FILE -- six more tries, over about a minute, since SourceForge has
# answered 503 for longer than three tries last.
fetch () {
  curl -fsSL --retry 6 --retry-all-errors --connect-timeout 30 --max-time 600 -o "$2" "$1"
}

# check_sha FILE SHA256 -- stop unless FILE has the pinned SHA-256.
check_sha () {
  local actual
  actual=$(sha256sum "$1" | cut -d' ' -f1)
  echo "sha256 $1 $actual"
  if [ -z "$2" ]; then
    echo "::error::$1 has no pinned SHA-256"
    return 1
  fi
  echo "$2  $1" | sha256sum -c -
}

# make_runner CMD... -- run-lisp FILE runs CMD... with FILE substituted
# for the word FILE.
make_runner () {
  local line="" word
  for word in "$@"; do
    if [ "$word" = FILE ]; then line+=' "$1"'; else line+=" $(printf '%q' "$word")"; fi
  done
  printf '#!/bin/sh\nexec%s\n' "$line" | sudo tee /usr/local/bin/run-lisp > /dev/null
  sudo chmod +x /usr/local/bin/run-lisp
  echo "run-lisp:"; cat /usr/local/bin/run-lisp
}

# note TEXT -- add a line to the job summary.
note () {
  echo "$1"
  echo "$1" >> "${GITHUB_STEP_SUMMARY:-/dev/null}"
}

# apt_install PACKAGE... -- install Ubuntu packages quietly, after
# refreshing the package index (the runner image's index can be stale).
apt_install () {
  sudo apt-get -o Acquire::Retries=3 -o Acquire::http::Timeout=60 update -qq
  sudo apt-get -o Acquire::Retries=3 -o Acquire::http::Timeout=60 install -y -qq "$@" > /dev/null
}
