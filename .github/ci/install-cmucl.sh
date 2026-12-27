#!/bin/bash
# CMUCL: the 32-bit x86 Linux binary release from common-lisp.net, which
# needs Ubuntu's i386 C library.
source "$(dirname "$0")/lib.sh"
V=21f
SHA=26bdeda311945396d38d288f3705f721c161ce028200f0cfb3e49fba0a83a21f
sudo dpkg --add-architecture i386
apt_install libc6:i386
fetch "https://common-lisp.net/project/cmucl/downloads/release/$V/cmucl-$V-x86-linux.tar.xz" cmucl.tar.xz
check_sha cmucl.tar.xz "$SHA"
mkdir -p "$LISP_HOME/cmucl"
tar xJf cmucl.tar.xz -C "$LISP_HOME/cmucl"
make_runner "$LISP_HOME/cmucl/bin/lisp" -noinit -batch -load FILE -eval '(unix:unix-exit 1)'
note "CMUCL $V (common-lisp.net binary release, released 2025-10-01)"
