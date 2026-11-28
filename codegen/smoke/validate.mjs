// Validates the smoke-test specs two ways: ajv against the real
// Vega-Lite v6 JSON schema, and vl.compile (the actual compiler).
import { readFileSync } from "node:fs";
import Ajv from "ajv";
import * as vl from "vega-lite";

const schema = JSON.parse(
  readFileSync(new URL("../node_modules/vega-lite/build/vega-lite-schema.json", import.meta.url), "utf8"),
);
const ajv = new Ajv({ strict: false, validateFormats: false });
const validate = ajv.compile(schema);

let failed = false;
for (const name of ["stacked", "progress", "seats", "prices", "cars", "brush", "ema", "layered"]) {
  const spec = JSON.parse(readFileSync(`out/${name}.json`, "utf8"));
  const okSchema = validate(spec);
  let okCompile = true;
  let compileErr = "";
  try {
    vl.compile(spec);
  } catch (e) {
    okCompile = false;
    compileErr = String(e?.message ?? e);
  }
  console.log(`${name}: ajv=${okSchema ? "PASS" : "FAIL"} vl.compile=${okCompile ? "PASS" : "FAIL"}`);
  if (!okSchema) {
    failed = true;
    console.log(JSON.stringify(validate.errors, null, 2).slice(0, 3000));
  }
  if (!okCompile) {
    failed = true;
    console.log("  compile error:", compileErr.slice(0, 800));
  }
}
process.exit(failed ? 1 : 0);
