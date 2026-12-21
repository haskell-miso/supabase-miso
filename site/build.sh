#!/bin/sh
# The website, in site/public/: the page (app/Main.hs, rendered by miso run),
# static/, and the library's API docs in docs/ (miso docs).  Needs the miso
# CLI and a C compiler; then `miso serve` in site/ serves it.
set -eu
cd "$(dirname "$0")"
rm -rf public
mkdir -p public
cp -R static/. public/
miso run
cd ..
miso docs --out site/public/docs
