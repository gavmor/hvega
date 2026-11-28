// Renders the smoke-test specs to SVG via the real Vega runtime
// (vl.compile -> vega.parse -> View.toSVG). PNG conversion is a
// separate step (see render_png.sh) so the SVG stays inspectable.
import { readFileSync, writeFileSync } from "node:fs";
import * as vl from "vega-lite";
import * as vega from "vega";

for (const name of ["stacked", "progress", "seats", "prices", "cars", "brush", "ema", "layered"]) {
  const spec = JSON.parse(readFileSync(`out/${name}.json`, "utf8"));
  const vgSpec = vl.compile(spec).spec;
  const view = new vega.View(vega.parse(vgSpec), { renderer: "svg" }).finalize();
  const svg = await view.toSVG();
  writeFileSync(`out/${name}.svg`, svg);
  console.log(`${name}: svg ${svg.length} bytes`);
}
