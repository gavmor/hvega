// Hybrid TypeScript AST + TypeChecker extractor.
// Walks TopLevelSpec in vega-lite's published .d.ts, resolves utility
// types through the checker, preserves names and Haddock comments, folds
// OrExpr/Nullable/boolean literals, and dumps a normalized IR as JSON.
//
// Entry point corrected from the original spec: vega-lite 6.5.0 publishes
// its types at build/index.d.ts (build/src/index.d.ts does not exist).
// TypeScript pinned to 5.9.x (classic API); typescript@7 is the native
// port and its JS API surface is not what this relies on.
import { writeFileSync } from "node:fs";
import path from "node:path";
import ts from "typescript";

export type IrType =
  | { kind: "prim"; name: "Text" | "Double" | "Bool" | "Value" }
  | { kind: "litStr"; value: string }
  | { kind: "litNum"; value: number }
  | { kind: "litBool"; value: boolean }
  | { kind: "list"; elem: IrType }
  | { kind: "tuple"; elems: IrType[] }
  | { kind: "map"; value: IrType }
  | { kind: "nullable"; inner: IrType }
  | { kind: "orExpr"; inner: IrType }
  | { kind: "orSignal"; inner: IrType }
  | { kind: "ref"; name: string }
  | { kind: "union"; members: IrType[] }
  | { kind: "inlineRecord"; fields: IrField[]; extraProps?: IrType };

export interface IrField {
  jsonName: string;
  optional: boolean;
  doc?: string;
  type: IrType;
}

export type IrDecl =
  | { kind: "enum"; name: string; doc?: string; values: string[] }
  | { kind: "record"; name: string; doc?: string; fields: IrField[]; extraProps?: IrType }
  | { kind: "sum"; name: string; doc?: string; members: IrType[] }
  | { kind: "alias"; name: string; doc?: string; target: IrType };

const entry = path.resolve("node_modules/vega-lite/build/index.d.ts");
const program = ts.createProgram([entry], {
  target: ts.ScriptTarget.ES2022,
  moduleResolution: ts.ModuleResolutionKind.Node10,
  strictNullChecks: true,
  skipLibCheck: true,
});
const checker = program.getTypeChecker();

const decls = new Map<string, IrDecl>();
const inProgress = new Set<string>();

// Recursion guard: anonymous (unnamed) types can be cyclic, e.g. an
// object type whose property is a union containing the same object type
// again. Named refs break the cycle via inProgress, but anonymous ones
// don't. Track the descent path and fail loudly instead of overflowing.
// NOTE: keep this cheap — do NOT call checker.typeToString per call
// (it dominates runtime on large types); stringify only when throwing.
let depth = 0;
const typeStack: ts.Type[] = [];

// Memoize completed extractions by type object identity. The checker
// interns shared anonymous types, so without this the same object is
// re-extracted at every occurrence — exponential on Vega-Lite's shared
// encode types. Sound: the extracted IR does not depend on the call
// site's hint (hints only name hoisted cyclic types, and the hoisted
// name is part of the memoized result).
const extractMemo = new Map<ts.Type, IrType>();

// Anonymous-type hoisting: the checker flattens unions, so a named alias
// like NumericValueRef never appears as a union member — its alternatives
// arrive as anonymous intersection/object types that reference the alias
// again (ProductionRule<T> = T | ({test} & T)[]). When such an anonymous
// object type is re-entered while its own extraction is still on the
// stack, allocate it a generated name, register it as a record decl once
// the outer extraction finishes, and return a ref. Keyed by type object
// identity (the checker interns these).
interface AnonFrame {
  hint: string;
  name?: string;
}
const anonFrames = new Map<ts.Type, AnonFrame>();
const usedNames = new Set<string>();

function allocateAnonName(hint: string): string {
  let base = sanitize(hint) || "Anon";
  if (!usedNames.has(base) && !decls.has(base)) {
    usedNames.add(base);
    return base;
  }
  let i = 2;
  while (usedNames.has(`${base}_${i}`) || decls.has(`${base}_${i}`)) i++;
  usedNames.add(`${base}_${i}`);
  return `${base}_${i}`;
}

function getDoc(sym?: ts.Symbol): string | undefined {
  if (!sym) return undefined;
  const text = ts.displayPartsToString(sym.getDocumentationComment(checker)).trim();
  return text.length > 0 ? text : undefined;
}

function nominalName(t: ts.Type): { name: string; sym: ts.Symbol } | undefined {
  const sym = t.aliasSymbol ?? t.getSymbol();
  if (!sym) return undefined;
  const raw = sym.getName();
  // Ignore anonymous types and TypeScript built-in utility aliases
  if (
    raw === "__type" ||
    raw === "__object" ||
    ["Partial", "Required", "Readonly", "Pick", "Omit", "Record", "Exclude", "Extract"].includes(raw)
  ) {
    return undefined;
  }
  // Distinguish instantiated generics so e.g. FieldDef<string> doesn't collide with FieldDef<Field>
  if (t.aliasTypeArguments?.length) {
    const args = t.aliasTypeArguments.map((a) => checker.typeToString(a)).join("_");
    return { name: sanitize(`${raw}_${args}`), sym };
  }
  return { name: sanitize(raw), sym };
}

function sanitize(s: string): string {
  return s.replace(/[^a-zA-Z0-9_]/g, "_").replace(/^_+/, "").replace(/_+/g, "_");
}

function extractType(t: ts.Type, allowNamedRef = true, hint = "Anon"): IrType {
  const memoized = extractMemo.get(t);
  if (memoized && allowNamedRef) return memoized;
  depth++;
  typeStack.push(t);
  try {
    if (depth > 150) {
      const path = typeStack.map((x) => checker.typeToString(x).slice(0, 120)).join("\n  <- ");
      throw new Error(`extractType recursion depth exceeded (anonymous type cycle?):\n${path}`);
    }
    const result = extractTypeInner(t, allowNamedRef, hint);
    if (allowNamedRef) extractMemo.set(t, result);
    return result;
  } finally {
    typeStack.pop();
    depth--;
  }
}

function extractTypeInner(t: ts.Type, allowNamedRef = true, hint = "Anon"): IrType {
  // 1. Primitives & literals
  if (t.flags & ts.TypeFlags.String) return { kind: "prim", name: "Text" };
  if (t.flags & ts.TypeFlags.Number) return { kind: "prim", name: "Double" };
  if (t.flags & ts.TypeFlags.Boolean) return { kind: "prim", name: "Bool" };
  if (t.flags & (ts.TypeFlags.Any | ts.TypeFlags.Unknown)) return { kind: "prim", name: "Value" };
  // Bare null / undefined (a property whose only value is null).
  if (t.flags & ts.TypeFlags.Null) return { kind: "nullable", inner: { kind: "prim", name: "Value" } };
  if (t.flags & ts.TypeFlags.Undefined) return { kind: "prim", name: "Value" };
  if (t.isStringLiteral()) return { kind: "litStr", value: t.value };
  if (t.isNumberLiteral()) return { kind: "litNum", value: t.value };
  if (t.flags & ts.TypeFlags.BooleanLiteral) {
    return { kind: "litBool", value: checker.typeToString(t) === "true" };
  }

  // 2. Arrays and tuples
  if (checker.isTupleType(t)) {
    const elems = checker.getTypeArguments(t as ts.TypeReference).map((e, i) => extractType(e, true, `${hint}_T${i}`));
    return { kind: "tuple", elems };
  }
  if (checker.isArrayType(t)) {
    const elem = checker.getTypeArguments(t as ts.TypeReference)[0];
    return { kind: "list", elem: elem ? extractType(elem, true, `${hint}_Elem`) : { kind: "prim", name: "Value" } };
  }

  // 2b. Function types (methods like String.charAt, Number.toFixed) can
  // never appear in a JSON spec. A property typed as a function is a
  // method, not a field; fall back to Value so no bogus empty record
  // decl is ever registered for it.
  if (t.getCallSignatures().length > 0) return { kind: "prim", name: "Value" };

  // 2c. The `object` keyword type (e.g. data rows in InlineDataset =
  // number[] | string[] | boolean[] | object[] | string | object) has
  // no properties and no string index, but it means "an arbitrary JSON
  // object" — emit it as a string map over Value, not an empty record
  // (which would encode every row as `{}` and lose the data).
  if (t.flags & ts.TypeFlags.NonPrimitive) {
    return { kind: "map", value: { kind: "prim", name: "Value" } };
  }

  // 3. Named declarations (interfaces & non-utility aliases)
  const named = allowNamedRef ? nominalName(t) : undefined;
  if (named) {
    if (!decls.has(named.name) && !inProgress.has(named.name)) {
      inProgress.add(named.name);
      registerNamed(named.name, named.sym, t);
      inProgress.delete(named.name);
    }
    return { kind: "ref", name: named.name };
  }

  // 4. Unions (with null, boolean, ExprRef, and SignalRef folding)
  if (t.isUnion()) {
    return normalizeUnion(t.types, hint);
  }

  // 5. Objects & intersections (TypeChecker already merges Pick/Omit/extends/A & B)
  // Anonymous-type hoisting: if this exact type object is already being
  // extracted further up the stack, this is a cycle — allocate it a
  // generated name (from the first encounter's hint) and return a ref.
  const frame = anonFrames.get(t);
  if (frame) {
    if (!frame.name) frame.name = allocateAnonName(frame.hint);
    return { kind: "ref", name: frame.name };
  }
  const myFrame: AnonFrame = { hint };
  anonFrames.set(t, myFrame);
  try {
    return extractObject(t, hint, myFrame);
  } finally {
    anonFrames.delete(t);
  }
}

function extractObject(t: ts.Type, hint: string, myFrame: AnonFrame): IrType {
  const props = checker.getPropertiesOfType(t);
  const strIndex = t.getStringIndexType();
  if (props.length === 0 && strIndex) {
    return { kind: "map", value: extractType(strIndex, true, `${hint}_Val`) };
  }

  const fields: IrField[] = props.flatMap((prop) => {
    const optional = (prop.flags & ts.SymbolFlags.Optional) !== 0;
    const rawPropType = checker.getTypeOfSymbol(prop);
    // Methods (pure function types) are not JSON fields; drop them.
    if (rawPropType.getCallSignatures().length > 0) return [];
    // normalizeUnion already strips undefined and folds an explicit null
    // into `nullable`, so pass the raw type straight through. (Do NOT use
    // checker.getNonNullableType here: it stack-overflows on Vega-Lite's
    // deeply intersected spec types.)
    return [
      {
        jsonName: prop.getName(),
        optional,
        doc: getDoc(prop),
        type: extractType(rawPropType, true, `${hint}_${sanitize(prop.getName())}`),
      },
    ];
  });

  const body = {
    kind: "inlineRecord" as const,
    fields,
    extraProps: strIndex ? extractType(strIndex, true, `${hint}_Val`) : undefined,
  };
  // The type turned out to be cyclic after all: publish it as a named
  // record decl and return a ref to it instead of the inline body.
  if (myFrame.name) {
    decls.set(myFrame.name, { kind: "record", name: myFrame.name, fields: body.fields, extraProps: body.extraProps });
    return { kind: "ref", name: myFrame.name };
  }
  return body;
}

function normalizeUnion(members: ts.Type[], hint = "Anon"): IrType {
  let hasNull = false;
  let hasExpr = false;
  let hasSignal = false;
  let hasTrue = false;
  let hasFalse = false;
  const rest: IrType[] = [];

  for (let i = 0; i < members.length; i++) {
    const m = members[i];
    if (m.flags & ts.TypeFlags.Undefined) continue;
    if (m.flags & ts.TypeFlags.Null) { hasNull = true; continue; }
    if (m.flags & ts.TypeFlags.BooleanLiteral) {
      if (checker.typeToString(m) === "true") hasTrue = true;
      else hasFalse = true;
      continue;
    }
    const symName = (m.aliasSymbol ?? m.getSymbol())?.getName();
    if (symName === "ExprRef") { hasExpr = true; continue; }
    if (symName === "SignalRef") { hasSignal = true; continue; }
    rest.push(extractType(m, true, `${hint}_M${i}`));
  }

  if (hasTrue && hasFalse) rest.push({ kind: "prim", name: "Bool" });
  else if (hasTrue) rest.push({ kind: "litBool", value: true });
  else if (hasFalse) rest.push({ kind: "litBool", value: false });

  let core: IrType =
    rest.length === 0
      ? { kind: "prim", name: "Value" }
      : rest.length === 1
        ? rest[0]
        : { kind: "union", members: rest };
  if (hasExpr) core = { kind: "orExpr", inner: core };
  if (hasSignal) core = { kind: "orSignal", inner: core };
  if (hasNull) core = { kind: "nullable", inner: core };
  return core;
}

function registerNamed(name: string, sym: ts.Symbol, t: ts.Type) {
  const doc = getDoc(sym);
  // Pure string literal union -> Haskell nullary enum
  if (t.isUnion() && t.types.every((m) => m.isStringLiteral())) {
    decls.set(name, {
      kind: "enum",
      name,
      doc,
      values: t.types.map((m) => (m as ts.StringLiteralType).value),
    });
    return;
  }

  const body = extractType(t, false, name);
  if (body.kind === "inlineRecord") {
    decls.set(name, { kind: "record", name, doc, fields: body.fields, extraProps: body.extraProps });
  } else if (body.kind === "union") {
    decls.set(name, { kind: "sum", name, doc, members: body.members });
  } else {
    decls.set(name, { kind: "alias", name, doc, target: body });
  }
}

// Entry point: walk from TopLevelSpec
const sf = program.getSourceFile(entry)!;
const modSym = checker.getSymbolAtLocation(sf)!;
const rootSym = checker.getExportsOfModule(modSym).find((s) => s.getName() === "TopLevelSpec")!;
const rootType = checker.getDeclaredTypeOfSymbol(rootSym);
registerNamed("TopLevelSpec", rootSym, rootType);

const out = [...decls.values()];
writeFileSync("ir.json", JSON.stringify(out, null, 2));
const byKind = out.reduce<Record<string, number>>((acc, d) => {
  acc[d.kind] = (acc[d.kind] ?? 0) + 1;
  return acc;
}, {});
console.log(`Extracted ${out.length} declarations from TopLevelSpec: ${JSON.stringify(byKind)}`);
