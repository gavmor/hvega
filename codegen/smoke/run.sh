#!/bin/bash
# Round-trip smoke test for the generated VegaLite.Schema modules:
# build the Haskell specs, encode to JSON, validate with ajv + vl.compile.
set -e
cd "$(dirname "$0")"
mkdir -p out
cd ../..
ghc -ihvega/src -icodegen/smoke --make -O0 -outputdir /tmp/vlgen-build -o /tmp/vlgen-smoke codegen/smoke/Smoke.hs
cd codegen/smoke
/tmp/vlgen-smoke
bun run validate.mjs
bun run render.mjs
