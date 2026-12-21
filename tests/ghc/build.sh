#!/usr/bin/env bash
# Builds the tests app with GHC's WebAssembly backend into public-ghc/ (in
# tests/), the page MicroHs's build has (static/index.html), with GHC's
# loader (ghc/index.js) for its script.  Run it in the wasm dev shell, from
# anywhere:
#
#   nix develop .#wasm --command tests/ghc/build.sh
#   PUBLIC_DIR=public-ghc node run.mjs      # in tests/
set -euo pipefail
tests="$(cd "$(dirname "$0")/.." && pwd)"
cd "$tests/.."

wasm32-wasi-cabal build exe:supabase-miso-tests
wasm="$(wasm32-wasi-cabal list-bin exe:supabase-miso-tests)"

out="$tests/public-ghc"
rm -rf "$out"
mkdir -p "$out"
# (the MicroHs build's script is a plain one, GHC's loader a module)
sed 's|<script src="index.js"></script>|<script type="module" src="index.js"></script>|' \
  "$tests/static/index.html" > "$out/index.html"
grep -q '<script type="module" src="index.js">' "$out/index.html"
cp "$tests/ghc/index.js" "$out/"
"$(wasm32-wasi-ghc --print-libdir)/post-link.mjs" --input "$wasm" --output "$out/ghc_wasm_jsffi.js"
cp "$wasm" "$out/app.wasm"
echo "==> Built $out"
