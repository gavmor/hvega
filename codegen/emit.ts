// Emits the extracted Vega-Lite IR (codegen/ir.json) as Haskell modules:
// one module per Tarjan SCC of the declaration graph, named
// VegaLite.Schema.<representative>, plus the VegaLite.Schema umbrella
// re-exporting them all, and the hvega.cabal module lists.
//
//   bun run emit.ts
//
// Conventions (see the design brief):
//  - Direct Data.Aeson.Encoding-style ToJSON instances, no Generic.
//  - DuplicateRecordFields + NoFieldSelectors + StrictData, so field
//    names stay clean (field, title, mark, axis) with zero prefix noise.
//  - Maybe = key omitted; Nullable a = explicit JSON null.
//  - OrExpr / OrSignal fold expression and signal references in.
//  - Enum and sum constructors are prefixed with their type name so the
//    umbrella re-export never sees a constructor clash.
import { existsSync, mkdirSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import path from "node:path";

type IrType =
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

interface IrField {
  jsonName: string;
  optional: boolean;
  doc?: string;
  type: IrType;
}

type IrDecl =
  | { kind: "enum"; name: string; doc?: string; values: string[] }
  | { kind: "record"; name: string; doc?: string; fields: IrField[]; extraProps?: IrType }
  | { kind: "sum"; name: string; doc?: string; members: IrType[] }
  | { kind: "alias"; name: string; doc?: string; target: IrType };

interface FinalField {
  jsonName: string;
  hsName: string;
  optional: boolean;
  doc?: string;
  type: IrType;
}

type FinalDecl =
  | { kind: "record"; name: string; doc?: string; fields: FinalField[]; extraProps?: IrType; extraHsName?: string }
  | { kind: "enum"; name: string; doc?: string; ctors: { ctor: string; value: string }[] }
  | { kind: "sum"; name: string; doc?: string; ctors: { ctor: string; member: IrType }[] }
  | { kind: "synonym"; name: string; doc?: string; target: IrType };

const ROOT = path.resolve(import.meta.dir, "..");
const IR_PATH = path.resolve(import.meta.dir, "ir.json");
const OUT_DIR = path.join(ROOT, "hvega", "src", "VegaLite", "Schema");
const UMBRELLA_PATH = path.join(ROOT, "hvega", "src", "VegaLite", "Schema.hs");
const CABAL_PATH = path.join(ROOT, "hvega", "hvega.cabal");

// Stage 3 override table: short names for the top-level parameterized
// spec aliases (TopLevelSpec expands GenericUnitSpec<Encoding<Field>,
// AnyMark>, GenericLayerSpec<...>, etc.). A Map, not a plain object:
// lookup by an arbitrary type name must not fall through to
// Object.prototype members ("valueOf", "toString", ...).
const OVERRIDES = new Map<string, string>([
  ["TopLevelUnitSpec_Field", "TopLevelUnitSpec"],
  ["TopLevel_LayerSpec_Field_", "TopLevelLayerSpec"],
  ["TopLevel_GenericConcatSpec_NonNormalizedSpec_", "TopLevelConcatSpec"],
  ["TopLevel_GenericVConcatSpec_NonNormalizedSpec_", "TopLevelVConcatSpec"],
  ["TopLevel_GenericHConcatSpec_NonNormalizedSpec_", "TopLevelHConcatSpec"],
]);

function sanitize(s: string): string {
  return s.replace(/[^a-zA-Z0-9_]/g, "_").replace(/^_+/, "").replace(/_+/g, "_");
}

function stripDocs(t: unknown): unknown {
  if (Array.isArray(t)) return t.map(stripDocs);
  if (t && typeof t === "object") {
    const out: Record<string, unknown> = {};
    for (const [k, v] of Object.entries(t as Record<string, unknown>)) {
      if (k === "doc") continue;
      out[k] = stripDocs(v);
    }
    return out;
  }
  return t;
}

function canonical(t: unknown): string {
  return JSON.stringify(stripDocs(t));
}

// ---------------------------------------------------------------------------
// Load + rename
// ---------------------------------------------------------------------------
let decls: IrDecl[] = JSON.parse(readFileSync(IR_PATH, "utf8"));

function renameRefs(t: IrType): IrType {
  switch (t.kind) {
    case "ref":
      return { kind: "ref", name: OVERRIDES.get(t.name) ?? t.name };
    case "list":
      return { kind: "list", elem: renameRefs(t.elem) };
    case "tuple":
      return { kind: "tuple", elems: t.elems.map(renameRefs) };
    case "map":
      return { kind: "map", value: renameRefs(t.value) };
    case "nullable":
    case "orExpr":
    case "orSignal":
      return { kind: t.kind, inner: renameRefs(t.inner) } as IrType;
    case "union":
      return { kind: "union", members: t.members.map(renameRefs) };
    case "inlineRecord":
      return {
        kind: "inlineRecord",
        fields: t.fields.map((f) => ({ ...f, type: renameRefs(f.type) })),
        extraProps: t.extraProps ? renameRefs(t.extraProps) : undefined,
      };
    default:
      return t;
  }
}

decls = decls.map((d) => {
  const name = OVERRIDES.get(d.name) ?? d.name;
  if (d.kind === "record") {
    return { ...d, name, fields: d.fields.map((f) => ({ ...f, type: renameRefs(f.type) })), extraProps: d.extraProps ? renameRefs(d.extraProps) : undefined };
  }
  if (d.kind === "sum") return { ...d, name, members: d.members.map(renameRefs) };
  if (d.kind === "alias") return { ...d, name, target: renameRefs(d.target) };
  return { ...d, name };
});

const declByName = new Map<string, IrDecl>(decls.map((d) => [d.name, d]));

// ---------------------------------------------------------------------------
// Alias resolution: an alias whose (dereferenced) core is a union or an
// inline record becomes a real enum/sum/record decl under its own name;
// the wrapper stack (nullable / orExpr / orSignal) is recorded so every
// use site of the name emits the wrapped Haskell type. Any other alias
// stays a Haskell type synonym carrying its full target type.
// ---------------------------------------------------------------------------
type Wrapper = "nullable" | "orExpr" | "orSignal";
const aliasWrappers = new Map<string, Wrapper[]>();

function deref(t: IrType, seen = new Set<string>()): IrType {
  if (t.kind === "ref") {
    const d = declByName.get(t.name);
    if (d && d.kind === "alias" && !seen.has(t.name)) {
      seen.add(t.name);
      return deref(d.target, seen);
    }
  }
  return t;
}

function stripWrappers(t: IrType): { wrappers: Wrapper[]; core: IrType } {
  const wrappers: Wrapper[] = [];
  let cur = t;
  while (cur.kind === "nullable" || cur.kind === "orExpr" || cur.kind === "orSignal") {
    wrappers.push(cur.kind);
    cur = cur.inner;
  }
  return { wrappers, core: cur };
}

const resolvedDecls: IrDecl[] = [];
for (const d of decls) {
  if (d.kind !== "alias") {
    resolvedDecls.push(d);
    continue;
  }
  const target = deref(d.target);
  const { wrappers, core } = stripWrappers(target);
  if (core.kind === "union" && core.members.every((m) => m.kind === "litStr")) {
    resolvedDecls.push({
      kind: "enum",
      name: d.name,
      doc: d.doc,
      values: core.members.map((m) => (m as { value: string }).value),
    });
    if (wrappers.length) aliasWrappers.set(d.name, wrappers);
  } else if (core.kind === "union") {
    resolvedDecls.push({ kind: "sum", name: d.name, doc: d.doc, members: core.members });
    if (wrappers.length) aliasWrappers.set(d.name, wrappers);
  } else if (core.kind === "inlineRecord") {
    resolvedDecls.push({
      kind: "record",
      name: d.name,
      doc: d.doc,
      fields: core.fields,
      extraProps: core.extraProps,
    });
    if (wrappers.length) aliasWrappers.set(d.name, wrappers);
  } else {
    // Synonym: keep the full (wrapped) target so the Haskell
    // `type Name = ...` carries the wrappers itself.
    resolvedDecls.push({ kind: "alias", name: d.name, doc: d.doc, target });
  }
}
decls = resolvedDecls;
declByName.clear();
for (const d of decls) declByName.set(d.name, d);

// ---------------------------------------------------------------------------
// Hoisting: every inlineRecord and every union in a type position becomes
// a named decl (structurally deduplicated), referenced by `ref`.
// ---------------------------------------------------------------------------
const usedNames = new Set<string>(decls.map((d) => d.name));
const shapeToName = new Map<string, string>();
const hoisted: IrDecl[] = [];

function freshName(ctx: string): string {
  let base = sanitize(ctx).slice(0, 64).replace(/_+$/, "") || "Anon";
  if (!/^[A-Za-z]/.test(base)) base = `T${base}`;
  if (!usedNames.has(base)) {
    usedNames.add(base);
    return base;
  }
  let i = 2;
  while (usedNames.has(`${base}_${i}`)) i++;
  usedNames.add(`${base}_${i}`);
  return `${base}_${i}`;
}

function hoistType(t: IrType, ctx: string): IrType {
  switch (t.kind) {
    case "inlineRecord": {
      const fields = t.fields.map((f) => ({ ...f, type: hoistType(f.type, `${ctx}_${sanitize(f.jsonName)}`) }));
      const extraProps = t.extraProps ? hoistType(t.extraProps, `${ctx}_Val`) : undefined;
      const key = canonical({ kind: "record", fields, extraProps });
      const existing = shapeToName.get(key);
      if (existing) return { kind: "ref", name: existing };
      const name = freshName(ctx);
      shapeToName.set(key, name);
      hoisted.push({ kind: "record", name, fields, extraProps });
      return { kind: "ref", name };
    }
    case "union": {
      if (t.members.length === 0) return { kind: "prim", name: "Value" };
      if (t.members.length === 1) return hoistType(t.members[0], ctx);
      const members = t.members.map((m, i) => hoistType(m, `${ctx}_M${i}`));
      const key = canonical({ kind: "sum", members });
      const existing = shapeToName.get(key);
      if (existing) return { kind: "ref", name: existing };
      const name = freshName(ctx);
      shapeToName.set(key, name);
      hoisted.push({ kind: "sum", name, members });
      return { kind: "ref", name };
    }
    case "list":
      return { kind: "list", elem: hoistType(t.elem, `${ctx}_Elem`) };
    case "tuple":
      return { kind: "tuple", elems: t.elems.map((e, i) => hoistType(e, `${ctx}_T${i}`)) };
    case "map":
      return { kind: "map", value: hoistType(t.value, `${ctx}_Val`) };
    case "nullable":
    case "orExpr":
    case "orSignal":
      return { kind: t.kind, inner: hoistType(t.inner, ctx) } as IrType;
    default:
      return t;
  }
}

for (const d of decls) {
  if (d.kind === "record") {
    for (const f of d.fields) f.type = hoistType(f.type, `${d.name}_${sanitize(f.jsonName)}`);
    if (d.extraProps) d.extraProps = hoistType(d.extraProps, `${d.name}_Val`);
  } else if (d.kind === "sum") {
    d.members = d.members.map((m, i) => hoistType(m, `${d.name}_M${i}`));
  } else if (d.kind === "alias") {
    d.target = hoistType(d.target, d.name);
  }
}
decls = [...decls, ...hoisted];
declByName.clear();
for (const d of decls) declByName.set(d.name, d);

// ---------------------------------------------------------------------------
// Shortening: generated names join a base with every generic argument
// (FieldOrDatumDefWithCondition_MarkPropFieldDef_Field_StandardType_
// string_Gradient_null, 173 chars), which makes the constructors users
// type absurd -- the color channel's was 135 chars. Two passes, both
// deterministic and collision-checked:
//   1. abbreviate recurring long segments (whole-segment match only);
//   2. greedily drop trailing segments while the name stays unique
//      (longest names first; a trimmed form may never steal another
//      decl's full name, a reserved name, or drop below 2 segments),
//      and drop the interior `Field` segment: it is the TS type
//      argument in e.g. PositionFieldDef<Field> and carries no
//      information in the Haskell name (PosFieldDef_Field_aggregate
//      becomes PosFieldDef_aggregate).
// The old -> new mapping for every renamed decl is written to
// codegen/names.json so old references stay resolvable.
// ---------------------------------------------------------------------------
const ABBREV = new Map<string, string>([
  ["FieldOrDatumDefWithCondition", "CondFieldDef"],
  ["ValueDefWithCondition", "CondValueDef"],
  ["ConditionalParameter", "CondParam"],
  ["ConditionalPredicate", "CondPred"],
  ["MarkPropFieldDef", "MarkPropField"],
  ["MarkPropFieldOrDatumDef", "MarkPropFieldOrDatum"],
  ["StandardType", "Std"],
  ["TypeForShape", "ShapeType"],
  ["PositionFieldDef", "PosFieldDef"],
  ["FacetedCompositeEncoding", "FacetedEnc"],
  ["CompositeEncoding", "Encoding"],
  ["SharedCompositeEncoding", "SharedEnc"],
  ["PrimitiveValue", "PrimValue"],
  ["TextEncodeEntry", "TextEncode"],
  ["DatumDef", "Datum"],
]);

const RESERVED_NAMES = new Set([
  "Text", "Double", "Bool", "Value", "Map", "Nullable", "OrExpr", "OrSignal", "Default",
]);

function abbreviateName(name: string): string {
  return name.split("_").map((seg) => ABBREV.get(seg) ?? seg).join("_");
}

function remapRefs(t: IrType, map: Map<string, string>): IrType {
  switch (t.kind) {
    case "ref":
      return { kind: "ref", name: map.get(t.name) ?? t.name };
    case "list":
      return { kind: "list", elem: remapRefs(t.elem, map) };
    case "tuple":
      return { kind: "tuple", elems: t.elems.map((e) => remapRefs(e, map)) };
    case "map":
      return { kind: "map", value: remapRefs(t.value, map) };
    case "nullable":
    case "orExpr":
    case "orSignal":
      return { kind: t.kind, inner: remapRefs(t.inner, map) } as IrType;
    case "union":
      return { kind: "union", members: t.members.map((m) => remapRefs(m, map)) };
    case "inlineRecord":
      return {
        kind: "inlineRecord",
        fields: t.fields.map((f) => ({ ...f, type: remapRefs(f.type, map) })),
        extraProps: t.extraProps ? remapRefs(t.extraProps, map) : undefined,
      };
    default:
      return t;
  }
}

const shortNames = new Map<string, string>();
{
  // 1. abbreviate; if two names abbreviate identically, revert the group.
  const abbrev = new Map<string, string>();
  const seen = new Map<string, string[]>();
  for (const d of decls) {
    const a = abbreviateName(d.name);
    abbrev.set(d.name, a);
    const list = seen.get(a) ?? [];
    list.push(d.name);
    seen.set(a, list);
  }
  for (const [a, originals] of seen) {
    if (originals.length > 1) for (const o of originals) abbrev.set(o, o);
  }
  const fullNames = new Set<string>(abbrev.values());
  // 2. greedy shortening, longest first (ties alphabetical for determinism).
  // Candidates, shortest first: every prefix of the name, and every
  // prefix of the name with the interior `Field` segment dropped.
  const claimed = new Set<string>();
  const order = [...decls].sort(
    (a, b) => abbrev.get(b.name)!.length - abbrev.get(a.name)!.length || (a.name < b.name ? -1 : 1),
  );
  for (const d of order) {
    const full = abbrev.get(d.name)!;
    const segs = full.split("_");
    const candidates = new Set<string>();
    for (let keep = 2; keep < segs.length; keep++) candidates.add(segs.slice(0, keep).join("_"));
    const fieldIdx = segs.findIndex((s, i) => i >= 1 && s === "Field");
    if (fieldIdx >= 1 && segs.length - 1 >= 2) {
      const dropped = [...segs.slice(0, fieldIdx), ...segs.slice(fieldIdx + 1)];
      for (let keep = 2; keep <= dropped.length; keep++) candidates.add(dropped.slice(0, keep).join("_"));
    }
    let chosen = full;
    for (const cand of [...candidates].sort((a, b) => a.length - b.length || (a < b ? -1 : 1))) {
      if (claimed.has(cand) || RESERVED_NAMES.has(cand)) continue;
      if (cand !== full && fullNames.has(cand)) continue;
      chosen = cand;
      break;
    }
    shortNames.set(d.name, chosen);
    claimed.add(chosen);
  }
  if (new Set(shortNames.values()).size !== shortNames.size) {
    throw new Error("shortening produced colliding names");
  }
  // Apply the rename to every decl and every reference.
  decls = decls.map((d) => {
    const name = shortNames.get(d.name)!;
    if (d.kind === "record") {
      return { ...d, name, fields: d.fields.map((f) => ({ ...f, type: remapRefs(f.type, shortNames) })), extraProps: d.extraProps ? remapRefs(d.extraProps, shortNames) : undefined };
    }
    if (d.kind === "sum") return { ...d, name, members: d.members.map((m) => remapRefs(m, shortNames)) };
    if (d.kind === "alias") return { ...d, name, target: remapRefs(d.target, shortNames) };
    return { ...d, name };
  });
  const remappedWrappers = new Map<string, Wrapper[]>();
  for (const [k, v] of aliasWrappers) remappedWrappers.set(shortNames.get(k) ?? k, v);
  aliasWrappers.clear();
  for (const [k, v] of remappedWrappers) aliasWrappers.set(k, v);
  declByName.clear();
  for (const d of decls) declByName.set(d.name, d);
  const renamed: Record<string, string> = {};
  for (const [oldName, newName] of shortNames) {
    if (oldName !== newName) renamed[oldName] = newName;
  }
  writeFileSync(path.resolve(import.meta.dir, "names.json"), JSON.stringify(renamed, null, 2) + "\n");
  const longest = Math.max(...[...shortNames.values()].map((n) => n.length));
  console.log(`Shortened ${Object.keys(renamed).length} names (longest final name: ${longest} chars)`);
}

// ---------------------------------------------------------------------------
// Finalization: field names, constructor names, sum -> enum / synonym
// ---------------------------------------------------------------------------
const HS_KEYWORDS = new Set([
  "as", "case", "class", "data", "default", "deriving", "do", "else", "foreign",
  "if", "import", "in", "infix", "infixl", "infixr", "instance", "let", "module",
  "newtype", "of", "proc", "rec", "then", "type", "where", "forall", "mdo",
]);

function hsFieldName(jsonName: string, taken: Set<string>): string {
  let base = jsonName.replace(/[^a-zA-Z0-9_]/g, "_").replace(/_+/g, "_").replace(/^_+/, "");
  if (!base) base = "field";
  if (/^[0-9]/.test(base)) base = `f_${base}`;
  if (HS_KEYWORDS.has(base)) base = `${base}_`;
  let name = base;
  let i = 2;
  while (taken.has(name)) {
    name = `${base}_${i++}`;
  }
  taken.add(name);
  return name;
}

function pascalCase(value: string): string {
  const parts = value.split(/[^a-zA-Z0-9]+/).filter((p) => p.length > 0);
  const joined = parts.map((p) => p[0].toUpperCase() + p.slice(1)).join("");
  if (!joined) return "Value";
  return /^[0-9]/.test(joined) ? `V${joined}` : joined;
}

function memberDescriptor(typeName: string, m: IrType): string {
  switch (m.kind) {
    case "litStr":
      return typeName + pascalCase(m.value);
    case "litNum": {
      const s = String(m.value).replace("-", "Neg").replace(".", "_");
      return `${typeName}Num${/^[0-9]/.test(s) ? s : pascalCase(s)}`;
    }
    case "litBool":
      return typeName + (m.value ? "True" : "False");
    case "prim":
      return typeName + m.name;
    case "ref":
      return typeName + m.name;
    case "list":
      return `${typeName}List`;
    case "tuple":
      return `${typeName}Tuple`;
    case "map":
      return `${typeName}Map`;
    case "nullable":
      return `${typeName}Nullable${memberSuffix(m.inner)}`;
    case "orExpr":
      return `${typeName}Expr${memberSuffix(m.inner)}`;
    case "orSignal":
      return `${typeName}Signal${memberSuffix(m.inner)}`;
    default:
      return `${typeName}Value`;
  }
}

function memberSuffix(m: IrType): string {
  switch (m.kind) {
    case "prim":
      return m.name;
    case "ref":
      return m.name;
    case "litStr":
      return pascalCase(m.value);
    case "litNum":
      return `Num${String(m.value).replace("-", "Neg").replace(".", "_")}`;
    case "litBool":
      return m.value ? "True" : "False";
    case "list":
      return "List";
    case "tuple":
      return "Tuple";
    case "map":
      return "Map";
    case "nullable":
      return `Nullable${memberSuffix(m.inner)}`;
    case "orExpr":
      return `Expr${memberSuffix(m.inner)}`;
    case "orSignal":
      return `Signal${memberSuffix(m.inner)}`;
    default:
      return "Value";
  }
}

function uniqueCtors(typeName: string, members: IrType[]): { ctor: string; member: IrType }[] {
  const taken = new Set<string>();
  return members.map((m) => {
    let ctor = memberDescriptor(typeName, m);
    if (taken.has(ctor)) {
      let i = 2;
      while (taken.has(`${ctor}_${i}`)) i++;
      ctor = `${ctor}_${i}`;
    }
    taken.add(ctor);
    return { ctor, member: m };
  });
}

// ---------------------------------------------------------------------------
// Haskell type printer. Returns { str, nullableHead }: nullableHead tracks
// whether the printed type's head is `Nullable`, so nested nullable
// aliases collapse (Nullable (Nullable T) == Nullable T) instead of
// doubling the null representation.
// ---------------------------------------------------------------------------
interface HsType {
  str: string;
  nullableHead: boolean;
}

function paren(s: string): string {
  return /^[A-Za-z_][A-Za-z0-9_'.]*$/.test(s) || /^\[.*\]$/.test(s) || /^\(.*\)$/.test(s) ? s : `(${s})`;
}

function applyWrappers(wrappers: Wrapper[], base: HsType): HsType {
  let cur = base;
  for (const w of [...wrappers].reverse()) {
    if (w === "nullable") {
      if (cur.nullableHead) continue;
      cur = { str: `Nullable ${paren(cur.str)}`, nullableHead: true };
    } else if (w === "orExpr") {
      if (/^OrExpr\b/.test(cur.str)) continue;
      cur = { str: `OrExpr ${paren(cur.str)}`, nullableHead: false };
    } else {
      if (/^OrSignal\b/.test(cur.str)) continue;
      cur = { str: `OrSignal ${paren(cur.str)}`, nullableHead: false };
    }
  }
  return cur;
}

function hsTypeOf(t: IrType): HsType {
  switch (t.kind) {
    case "prim":
      return { str: t.name, nullableHead: false };
    case "litStr":
      return { str: "Text", nullableHead: false };
    case "litNum":
      return { str: "Double", nullableHead: false };
    case "litBool":
      return { str: "Bool", nullableHead: false };
    case "ref": {
      const wrappers = aliasWrappers.get(t.name);
      const base: HsType = { str: t.name, nullableHead: false };
      return wrappers ? applyWrappers(wrappers, base) : base;
    }
    case "list": {
      const e = hsTypeOf(t.elem);
      return { str: `[${e.str}]`, nullableHead: false };
    }
    case "tuple":
      return { str: `(${t.elems.map((e) => hsTypeOf(e).str).join(", ")})`, nullableHead: false };
    case "map": {
      const v = hsTypeOf(t.value);
      return { str: `Map.Map Text ${paren(v.str)}`, nullableHead: false };
    }
    case "nullable":
      return applyWrappers(["nullable"], hsTypeOf(t.inner));
    case "orExpr":
      return applyWrappers(["orExpr"], hsTypeOf(t.inner));
    case "orSignal":
      return applyWrappers(["orSignal"], hsTypeOf(t.inner));
    default:
      throw new Error(`hsTypeOf: unexpected node ${JSON.stringify(t).slice(0, 120)}`);
  }
}

function refsOf(t: IrType, acc = new Set<string>()): Set<string> {
  switch (t.kind) {
    case "ref":
      acc.add(t.name);
      break;
    case "list":
      refsOf(t.elem, acc);
      break;
    case "tuple":
      for (const e of t.elems) refsOf(e, acc);
      break;
    case "map":
      refsOf(t.value, acc);
      break;
    case "nullable":
    case "orExpr":
    case "orSignal":
      refsOf(t.inner, acc);
      break;
    default:
      break;
  }
  return acc;
}

// ---------------------------------------------------------------------------
// Convert IrDecls to FinalDecls
// ---------------------------------------------------------------------------
const finalDecls: FinalDecl[] = [];
for (const d of decls) {
  if (d.kind === "record") {
    const taken = new Set<string>();
    const fields: FinalField[] = d.fields.map((f) => ({
      jsonName: f.jsonName,
      hsName: hsFieldName(f.jsonName, taken),
      optional: f.optional,
      doc: f.doc,
      type: f.type,
    }));
    let extraProps = d.extraProps;
    let extraHsName: string | undefined;
    if (extraProps) {
      // The extra-props holder never appears in JSON output; it just needs
      // a field name that does not collide with a real field.
      extraHsName = hsFieldName("extraProps", taken);
    }
    finalDecls.push({ kind: "record", name: d.name, doc: d.doc, fields, extraProps, extraHsName });
  } else if (d.kind === "enum") {
    const taken = new Set<string>();
    const ctors = d.values.map((v) => {
      let ctor = d.name + pascalCase(v);
      if (taken.has(ctor)) {
        let i = 2;
        while (taken.has(`${ctor}_${i}`)) i++;
        ctor = `${ctor}_${i}`;
      }
      taken.add(ctor);
      return { ctor, value: v };
    });
    finalDecls.push({ kind: "enum", name: d.name, doc: d.doc, ctors });
  } else if (d.kind === "sum") {
    // Dedupe members by canonical form (two `Text` members are one).
    const seen = new Set<string>();
    const members: IrType[] = [];
    for (const m of d.members) {
      const key = canonical(m);
      if (seen.has(key)) continue;
      seen.add(key);
      members.push(m);
    }
    if (members.length === 0) {
      throw new Error(`sum ${d.name} has no members after dedup`);
    }
    if (members.every((m) => m.kind === "litStr")) {
      const taken = new Set<string>();
      const ctors = members.map((m) => {
        const value = (m as { value: string }).value;
        let ctor = d.name + pascalCase(value);
        if (taken.has(ctor)) {
          let i = 2;
          while (taken.has(`${ctor}_${i}`)) i++;
          ctor = `${ctor}_${i}`;
        }
        taken.add(ctor);
        return { ctor, value };
      });
      finalDecls.push({ kind: "enum", name: d.name, doc: d.doc, ctors });
    } else if (members.length === 1) {
      finalDecls.push({ kind: "synonym", name: d.name, doc: d.doc, target: members[0] });
    } else {
      finalDecls.push({ kind: "sum", name: d.name, doc: d.doc, ctors: uniqueCtors(d.name, members) });
    }
  } else {
    finalDecls.push({ kind: "synonym", name: d.name, doc: d.doc, target: d.target });
  }
}

// ---------------------------------------------------------------------------
// Tarjan SCC over the final declaration graph; one module per SCC.
// ---------------------------------------------------------------------------
function declRefs(d: FinalDecl): Set<string> {
  const acc = new Set<string>();
  if (d.kind === "record") {
    for (const f of d.fields) refsOf(f.type, acc);
    if (d.extraProps) refsOf(d.extraProps, acc);
  } else if (d.kind === "sum") {
    for (const c of d.ctors) refsOf(c.member, acc);
  } else if (d.kind === "synonym") {
    refsOf(d.target, acc);
  }
  return acc;
}

const finalByName = new Map<string, FinalDecl>(finalDecls.map((d) => [d.name, d]));
const graph = new Map<string, string[]>();
for (const d of finalDecls) {
  const refs = [...declRefs(d)].filter((r) => finalByName.has(r));
  for (const r of refs) {
    if (!finalByName.has(r)) throw new Error(`dangling ref ${d.name} -> ${r}`);
  }
  graph.set(d.name, refs.sort());
}

const sccs: string[][] = [];
{
  const index = new Map<string, number>();
  const lowlink = new Map<string, number>();
  const onStack = new Set<string>();
  const stack: string[] = [];
  let counter = 0;
  const strongconnect = (v: string): void => {
    index.set(v, counter);
    lowlink.set(v, counter);
    counter++;
    stack.push(v);
    onStack.add(v);
    for (const w of graph.get(v) ?? []) {
      if (!index.has(w)) {
        strongconnect(w);
        lowlink.set(v, Math.min(lowlink.get(v)!, lowlink.get(w)!));
      } else if (onStack.has(w)) {
        lowlink.set(v, Math.min(lowlink.get(v)!, index.get(w)!));
      }
    }
    if (lowlink.get(v) === index.get(v)) {
      const scc: string[] = [];
      for (;;) {
        const w = stack.pop()!;
        onStack.delete(w);
        scc.push(w);
        if (w === v) break;
      }
      sccs.push(scc.sort());
    }
  };
  for (const d of finalDecls) {
    if (!index.has(d.name)) strongconnect(d.name);
  }
}

const sccOf = new Map<string, number>();
sccs.forEach((scc, i) => {
  for (const n of scc) sccOf.set(n, i);
});
// Representative: the member other SCCs depend on most (in-degree across
// SCC boundaries); ties break alphabetically.
const sccInDegree = new Map<number, Map<string, number>>();
for (const d of finalDecls) {
  for (const r of graph.get(d.name) ?? []) {
    const a = sccOf.get(d.name)!;
    const b = sccOf.get(r)!;
    if (a === b) continue;
    if (!sccInDegree.has(b)) sccInDegree.set(b, new Map());
    const m = sccInDegree.get(b)!;
    m.set(r, (m.get(r) ?? 0) + 1);
  }
}
const sccRep = sccs.map((scc, i) => {
  const deg = sccInDegree.get(i) ?? new Map<string, number>();
  return [...scc].sort((a, b) => (deg.get(b) ?? 0) - (deg.get(a) ?? 0) || (a < b ? -1 : 1))[0];
});
const sccModule = sccRep.map((rep) => `VegaLite.Schema.${rep}`);

// ---------------------------------------------------------------------------
// Emission
// ---------------------------------------------------------------------------
const HEADER = `-- Generated by codegen/emit.ts from vega-lite 6.5.0 -- do not edit by hand.
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}
`;

function docComment(doc: string | undefined, prefix: string): string {
  if (!doc) return "";
  return doc
    .split("\n")
    .map((l) => `${prefix} ${l}`.replace(/\s+$/, ""))
    .join("\n") + "\n";
}

function fieldDocComment(doc: string | undefined): string {
  if (!doc) return "";
  return ` -- ^ ${doc.replace(/\s+/g, " ").trim()}`;
}

interface ModuleUsage {
  toJSON: boolean;
  object: boolean;
  fieldPairs: boolean;
  valueType: boolean;
  textType: boolean;
  mapType: boolean;
  maybe: boolean;
  keyFromText: boolean;
  runtimeDefault: boolean;
  runtimeNullable: boolean;
  runtimeOrExpr: boolean;
  runtimeOrSignal: boolean;
}

function scanUsage(t: IrType, u: ModuleUsage): void {
  switch (t.kind) {
    case "prim":
      if (t.name === "Value") u.valueType = true;
      if (t.name === "Text") u.textType = true;
      break;
    case "litStr":
      u.textType = true;
      break;
    case "ref": {
      // Wrappers recorded for a converted alias are applied by hsTypeOf
      // at use sites, so they must be counted here too, or the Runtime
      // import goes missing.
      const wrappers = aliasWrappers.get(t.name);
      if (wrappers) {
        if (wrappers.includes("nullable")) u.runtimeNullable = true;
        if (wrappers.includes("orExpr")) u.runtimeOrExpr = true;
        if (wrappers.includes("orSignal")) u.runtimeOrSignal = true;
      }
      break;
    }
    case "map":
      u.mapType = true;
      u.textType = true;
      scanUsage(t.value, u);
      break;
    case "list":
      scanUsage(t.elem, u);
      break;
    case "tuple":
      for (const e of t.elems) scanUsage(e, u);
      break;
    case "nullable":
      u.runtimeNullable = true;
      scanUsage(t.inner, u);
      break;
    case "orExpr":
      u.runtimeOrExpr = true;
      scanUsage(t.inner, u);
      break;
    case "orSignal":
      u.runtimeOrSignal = true;
      scanUsage(t.inner, u);
      break;
    default:
      break;
  }
}

function emitDecl(d: FinalDecl, u: ModuleUsage): string {
  if (d.kind === "synonym") {
    scanUsage(d.target, u);
    const t = hsTypeOf(d.target);
    return `${docComment(d.doc, "-- |")}type ${d.name} = ${t.str}\n`;
  }
  if (d.kind === "enum") {
    u.toJSON = true;
    u.textType = true;
    const ctors = d.ctors.map((c, i) => `  ${i === 0 ? "=" : "|"} ${c.ctor}`).join("\n");
    const insts = d.ctors
      .map((c) => `  toJSON ${c.ctor} = toJSON (${JSON.stringify(c.value)} :: Text)`)
      .join("\n");
    return (
      `${docComment(d.doc, "-- |")}data ${d.name}\n${ctors}\n  deriving (Show, Eq)\n\n` +
      `instance ToJSON ${d.name} where\n${insts}\n`
    );
  }
  if (d.kind === "sum") {
    u.toJSON = true;
    const parts: string[] = [];
    parts.push(`${docComment(d.doc, "-- |")}data ${d.name}`);
    d.ctors.forEach((c, i) => {
      scanUsage(c.member, u);
      const t = hsTypeOf(c.member);
      const isNullary = c.member.kind === "litStr" || c.member.kind === "litNum" || c.member.kind === "litBool";
      parts.push(`  ${i === 0 ? "=" : "|"} ${c.ctor}${isNullary ? "" : ` ${paren(t.str)}`}`);
    });
    parts.push("  deriving (Show, Eq)");
    parts.push("");
    parts.push(`instance ToJSON ${d.name} where`);
    for (const c of d.ctors) {
      const m = c.member;
      if (m.kind === "litStr") {
        parts.push(`  toJSON ${c.ctor} = toJSON (${JSON.stringify(m.value)} :: Text)`);
      } else if (m.kind === "litNum") {
        parts.push(`  toJSON ${c.ctor} = toJSON (${m.value} :: Double)`);
      } else if (m.kind === "litBool") {
        parts.push(`  toJSON ${c.ctor} = toJSON ${m.value ? "True" : "False"}`);
      } else {
        parts.push(`  toJSON (${c.ctor} v) = toJSON v`);
      }
    }
    return parts.join("\n") + "\n";
  }
  // record
  u.toJSON = true;
  u.object = true;
  if (d.fields.length > 0) u.fieldPairs = true;
  const allOptional = d.fields.every((f) => f.optional);
  if (allOptional) u.runtimeDefault = true;
  if (d.fields.some((f) => f.optional)) u.maybe = true;
  if (d.extraProps) {
    u.mapType = true;
    u.textType = true;
    u.keyFromText = true;
    scanUsage(d.extraProps, u);
  }
  const lines: string[] = [];
  lines.push(`${docComment(d.doc, "-- |")}data ${d.name} = ${d.name}`);
  if (d.fields.length === 0 && !d.extraProps) {
    lines[lines.length - 1] = `${docComment(d.doc, "-- |")}data ${d.name} = ${d.name}`;
    lines.push("  deriving (Show, Eq)");
  } else {
    const allFields = [...d.fields];
    const fieldLines = allFields.map((f, i) => {
      scanUsage(f.type, u);
      const t = hsTypeOf(f.type);
      const hs = f.optional ? `Maybe ${paren(t.str)}` : t.str;
      return `  ${i === 0 ? "{" : ","} ${f.hsName} :: ${hs}${fieldDocComment(f.doc)}`;
    });
    if (d.extraProps) {
      const v = hsTypeOf(d.extraProps);
      fieldLines.push(
        `  ${allFields.length === 0 ? "{" : ","} ${d.extraHsName} :: Map.Map Text ${paren(v.str)}`,
      );
    }
    fieldLines.push("  } deriving (Show, Eq)");
    lines.push(...fieldLines);
  }
  lines.push("");
  if (allOptional) {
    const args = [
      ...d.fields.map(() => "Nothing"),
      ...(d.extraProps ? ["Map.empty"] : []),
    ];
    lines.push(`instance Default ${d.name} where`);
    lines.push(`  def = ${d.name}${args.length ? ` ${args.join(" ")}` : ""}`);
    lines.push("");
  }
  lines.push(`instance ToJSON ${d.name} where`);
  if (d.fields.length === 0 && !d.extraProps) {
    lines.push(`  toJSON _ = object []`);
  } else {
    const entries: string[] = [];
    for (const f of d.fields) {
      if (f.optional) entries.push(`("${f.jsonName}" .=) <$> x.${f.hsName}`);
      else entries.push(`Just ("${f.jsonName}" .= x.${f.hsName})`);
    }
    const hasOptional = d.fields.some((f) => f.optional);
    let expr: string;
    if (hasOptional) {
      expr = `object $ catMaybes\n    [ ${entries.join("\n    , ")} ]`;
    } else {
      const plain = d.fields.map((f) => `("${f.jsonName}" .= x.${f.hsName})`);
      expr = `object\n    [ ${plain.join("\n    , ")} ]`;
    }
    if (d.extraProps) {
      const extra = `[(fromText k, toJSON v) | (k, v) <- Map.toList x.${d.extraHsName}]`;
      expr = hasOptional
        ? `object (catMaybes\n    [ ${entries.join("\n    , ")} ] ++ ${extra})`
        : `object\n    ([ ${d.fields.map((f) => `("${f.jsonName}" .= x.${f.hsName})`).join("\n    , ")} ] ++ ${extra})`;
    }
    lines.push(`  toJSON x = ${expr}`);
  }
  return lines.join("\n") + "\n";
}

// ---------------------------------------------------------------------------
// Write modules
// ---------------------------------------------------------------------------
rmSync(OUT_DIR, { recursive: true, force: true });
mkdirSync(OUT_DIR, { recursive: true });

const moduleNames: string[] = [];
sccs.forEach((scc, i) => {
  const modName = sccModule[i];
  const rep = sccRep[i];
  moduleNames.push(modName);
  const declsHere = scc.map((n) => finalByName.get(n)!).sort((a, b) => (a.name < b.name ? -1 : 1));
  const u: ModuleUsage = {
    toJSON: false, object: false, fieldPairs: false, valueType: false, textType: false, mapType: false,
    maybe: false, keyFromText: false, runtimeDefault: false, runtimeNullable: false, runtimeOrExpr: false, runtimeOrSignal: false,
  };
  const bodies = declsHere.map((d) => emitDecl(d, u));
  // Cross-module imports.
  const imports = new Set<string>();
  for (const d of declsHere) {
    for (const r of declRefs(d)) {
      const j = sccOf.get(r)!;
      if (j !== i) imports.add(sccModule[j]);
    }
  }
  const importLines: string[] = [];
  const aesonParts: string[] = [];
  if (u.toJSON) aesonParts.push("ToJSON (..)");
  if (u.valueType) aesonParts.push("Value");
  if (u.object) aesonParts.push("object");
  if (u.fieldPairs) aesonParts.push("(.=)");
  if (aesonParts.length) importLines.push(`import Data.Aeson (${aesonParts.join(", ")})`);
  if (u.keyFromText) importLines.push("import Data.Aeson.Key (fromText)");
  if (u.textType) importLines.push("import Data.Text (Text)");
  if (u.mapType) importLines.push("import qualified Data.Map.Strict as Map");
  if (u.maybe) importLines.push("import Data.Maybe (catMaybes)");
  const runtimeParts: string[] = [];
  if (u.runtimeDefault) runtimeParts.push("Default (..)");
  if (u.runtimeNullable) runtimeParts.push("Nullable (..)");
  if (u.runtimeOrExpr) runtimeParts.push("OrExpr (..)");
  if (u.runtimeOrSignal) runtimeParts.push("OrSignal (..)");
  if (runtimeParts.length) importLines.push(`import VegaLite.Runtime (${runtimeParts.join(", ")})`);
  for (const m of [...imports].sort()) importLines.push(`import ${m}`);
  const content =
    HEADER +
    `\nmodule ${modName} where\n\n` +
    (importLines.length ? importLines.join("\n") + "\n\n" : "") +
    bodies.join("\n");
  writeFileSync(path.join(OUT_DIR, `${rep}.hs`), content);
});

// Umbrella: re-export every SCC module plus the Runtime.
const umbrellaExports = ["  ( module VegaLite.Runtime", ...moduleNames.map((m) => `  , module ${m}`)];
const umbrellaImports = ["import VegaLite.Runtime", ...moduleNames.map((m) => `import ${m}`)];
writeFileSync(
  UMBRELLA_PATH,
  HEADER +
    `\nmodule VegaLite.Schema\n${umbrellaExports.join("\n")}\n  ) where\n\n${umbrellaImports.join("\n")}\n`,
);

// ---------------------------------------------------------------------------
// hvega.cabal: library exposed-modules / other-modules / containers dep
// ---------------------------------------------------------------------------
function replaceBlock(lines: string[], key: string, entries: string[]): void {
  const idx = lines.findIndex((l) => l.startsWith(`  ${key}:`));
  if (idx === -1) throw new Error(`cabal: no ${key} in library stanza`);
  let end = idx + 1;
  // Continuation lines are indented deeper than the 2-space key indent;
  // the next key line (e.g. `  other-modules:`) has exactly 2 spaces.
  while (end < lines.length && /^   /.test(lines[end])) end++;
  const first = `  ${key}:`.padEnd(23) + entries[0];
  const rest = entries.slice(1).map((e) => " ".repeat(23) + e);
  lines.splice(idx, end - idx, first, ...rest);
}

{
  const cabalLines = readFileSync(CABAL_PATH, "utf8").split("\n");
  const libIdx = cabalLines.findIndex((l) => l === "library");
  if (libIdx === -1) throw new Error("cabal: no library stanza");
  let stanzaEnd = libIdx + 1;
  while (stanzaEnd < cabalLines.length && (cabalLines[stanzaEnd] === "" || cabalLines[stanzaEnd].startsWith(" ") || cabalLines[stanzaEnd].startsWith("\t"))) stanzaEnd++;
  const stanza = cabalLines.slice(libIdx, stanzaEnd);
  const exposed = ["Graphics.Vega.VegaLite", "Graphics.Vega.Tutorials.VegaLite", "VegaLite.Runtime", "VegaLite.Schema"];
  const others = [
    "Graphics.Vega.VegaLite.Configuration",
    "Graphics.Vega.VegaLite.Core",
    "Graphics.Vega.VegaLite.Data",
    "Graphics.Vega.VegaLite.Foundation",
    "Graphics.Vega.VegaLite.Geometry",
    "Graphics.Vega.VegaLite.Input",
    "Graphics.Vega.VegaLite.Legend",
    "Graphics.Vega.VegaLite.Mark",
    "Graphics.Vega.VegaLite.Output",
    "Graphics.Vega.VegaLite.Scale",
    "Graphics.Vega.VegaLite.Selection",
    "Graphics.Vega.VegaLite.Specification",
    "Graphics.Vega.VegaLite.Time",
    "Graphics.Vega.VegaLite.Transform",
    ...moduleNames,
  ].sort();
  replaceBlock(stanza, "exposed-modules", exposed);
  replaceBlock(stanza, "other-modules", others);
  // containers (for Data.Map.Strict) in the library build-depends.
  const bdIdx = stanza.findIndex((l) => l.includes("unordered-containers"));
  if (bdIdx === -1) throw new Error("cabal: no unordered-containers line in library stanza");
  if (!stanza.some((l) => l.includes("containers >="))) {
    stanza.splice(bdIdx + 1, 0, " ".repeat(21) + ", containers >= 0.5.7 && < 0.9");
  }
  cabalLines.splice(libIdx, stanzaEnd - libIdx, ...stanza);
  writeFileSync(CABAL_PATH, cabalLines.join("\n"));
}

// ---------------------------------------------------------------------------
// Stats
// ---------------------------------------------------------------------------
const byKind: Record<string, number> = {};
for (const d of finalDecls) byKind[d.kind] = (byKind[d.kind] ?? 0) + 1;
const nonTrivial = sccs.filter((s) => s.length > 1);
console.log(`Final decls: ${finalDecls.length} ${JSON.stringify(byKind)}`);
console.log(`Modules: ${sccs.length} (non-trivial SCCs: ${nonTrivial.length}, largest: ${Math.max(...sccs.map((s) => s.length))})`);
console.log(`Hoisted decls: ${hoisted.length}`);
console.log(`Alias wrappers applied at use sites: ${aliasWrappers.size}`);
for (const s of nonTrivial) console.log(`  SCC(${s.length}): ${s.join(", ")}`);
