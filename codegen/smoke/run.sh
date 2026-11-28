#!/bin/bash
# Round-trip smoke test for the generated VegaLite.Schema modules:
# build the Haskell specs, encode to JSON, validate with ajv + vl.compile.
set -e
cd "$(dirname "$0")"
mkdir -p out
cd ../..
# -Wno-ambiguous-fields: GHC 9.4 warns on every DuplicateRecordFields
# record update whose field name exists on several generated record
# types, even when the type is pinned by a signature or annotation.
# The updates here are all type-pinned, so the warnings carry no
# information; the generated library modules themselves are -Wall clean.
ghc -ihvega/src -icodegen/smoke --make -O0 -Wno-ambiguous-fields -outputdir /tmp/vlgen-build -o /tmp/vlgen-smoke codegen/smoke/Smoke.hs
cd codegen/smoke
/tmp/vlgen-smoke
bun run validate.mjs
bun run render.mjs
