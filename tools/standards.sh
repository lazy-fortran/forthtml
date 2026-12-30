#!/bin/sh
# Fetches the published tests that test/html_standard.f90 reads: tools/standards.sh FOLDER
set -eu
mkdir -p "$1"
cd "$1"
[ -d html5lib-tests ] || git clone -q --depth 1 https://github.com/html5lib/html5lib-tests
if [ ! -d wpt ]; then
  git clone -q --depth 1 --filter=blob:none --sparse https://github.com/web-platform-tests/wpt
  git -C wpt sparse-checkout set html/syntax/parsing/resources url/resources \
    encoding/legacy-mb-japanese encoding/legacy-mb-korean encoding/legacy-mb-schinese encoding/legacy-mb-tchinese
fi
