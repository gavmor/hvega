# Code generator: TypeScript Compiler API -> Haskell ADTs for Vega-Lite 6.5.0
#
# The generated `VegaLite.Schema.*` modules are checked in (they are the
# deliverable); the intermediate IR and node_modules are not.
#
# Regenerate:
#   bun install            # vega-lite 6.5.0 + typescript 5.9 (pinned in package.json)
#   bun run extract.ts     # TypeChecker walk from TopLevelSpec -> ir.json
#   bun run emit.ts        # IR -> hvega/src/VegaLite/Schema/*.hs + umbrella + cabal lists
#   bash smoke/run.sh      # build 3 specs, validate with ajv + vl.compile
#
# Design (hybrid AST + TypeChecker):
# - The TypeChecker flattens Pick/Omit/Partial/extends/intersections, so
#   the extractor sees merged records; named declarations are intercepted
#   via type.aliasSymbol, so generic aliases survive as parametric ADTs
#   instead of being monomorphized away.
# - strictNullChecks: true (otherwise null/undefined vanish from unions).
# - Maybe = key omitted; Nullable a = explicit JSON null (axis: null
#   disables the axis, omitting it renders the default).
# - boolean literals fold back into Bool; ExprRef/SignalRef fold into
#   OrExpr / OrSignal wrappers.
# - Anonymous recursive types (vega's ProductionRule/NumericValueRef
#   encode machinery) are hoisted to generated record decls on re-entry;
#   completed extractions are memoized by type identity, or the shared
#   encode types blow up exponentially.
# - Function-typed properties (String/Number/Object prototype methods)
#   are skipped: they are methods, not JSON fields.
# - The TS `object` type (data rows in InlineDataset) maps to
#   Map Text Value, not an empty record (which would encode rows as {}).
# - Tarjan SCC over the decl graph -> one module per SCC, named after its
#   most-depended-upon member; VegaLite.Schema re-exports them all.
# - Direct ToJSON instances, no Generic; Default only for all-optional
#   records (VegaLite.Runtime defines Default, so no new package dep).
#
# Known warts (faithful to the checker, not bugs in the emitter):
# - Names are shortened in emit.ts (segment abbreviations +
#   greedy tail-trim + dropping the interior `Field` generic-arg
#   segment, all collision-checked; mapping in codegen/names.json):
#   273 of 726 decls renamed, longest final name 64 chars. The colour
#   channel's constructor went from 135 chars to 42:
#   FacetedEnc_colorCondFieldDef_MarkPropField; the exponential
#   aggregate constructor is PosFieldDef_aggregateExponentialDef (37).
#   Remaining wart: condition sums double their member names
#   (CondValueDef_MarkPropFieldOrDatum_Std_5..._Std_3, 72 chars) —
#   the _N suffixes are hoist dedup counters, and sum constructors
#   must stay prefixed with the sum name for umbrella uniqueness.
# - The NumericValueRef encode chain keeps path-like names
#   (TextEncode_angle_M1_exponent_M3_...): the tail-trim gives each
#   level its shortest distinguishing prefix, but the levels differ
#   only by nesting depth, so they stay long.
# - TopLevelUnitSpec_data has 36 constructors: the checker distributes
#   intersections, so the `data` union includes UrlData & InlineData
#   style combinations alongside the 6 named variants.
# - TS types vs JSON schema: no divergence on aggregates. The TS
#   types carry ExponentialDef / ExponentialBDef records
#   ({exponential: n}), and the 6.5.0 JSON schema's `Aggregate`
#   definition is an anyOf that includes them. The plain strings
#   'exponential'/'exponentialb' live in AggregateOp, which is what
#   transforms use. (An earlier note here claimed the schema was
#   string-only; the ema smoke test proved that wrong — ajv passes.)
