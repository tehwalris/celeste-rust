// ONE FILE: the page built with `--mode one` (v2/dist-one) and the data of a
// PUBLIC folder (`rewrite site publish`: all it holds is public already) as
// OUT/index.html, the data in an archive inside it (`data.ts` `inside`), and the
// font's licence beside it.
// `--layers beside`: the in-depth layers (most of the bytes) stay files,
// OUT/data/CAT/LEVEL.layers, fetched when a room's in-depth view opens.
//
//   node v2/one.mjs PUBLIC OUT [--layers inside|beside]

import { cpSync, existsSync, mkdirSync, readdirSync, readFileSync, writeFileSync } from "node:fs";
import { gzipSync } from "node:zlib";

const [pub, out, flag, how = "inside"] = process.argv.slice(2);
if (!pub || !out || (flag !== undefined && flag !== "--layers") || !["inside", "beside"].includes(how)) throw new Error("usage: node v2/one.mjs PUBLIC OUT [--layers inside|beside]");
const data = `${pub}/data`;
if (!existsSync(`${pub}/index.html`) || !existsSync(`${data}/site.json`)) throw new Error(`${pub}: not a public folder (rewrite site publish)`);
if (existsSync(out)) throw new Error(`${out}: there already (it is made new)`);

const names = ["site.json"];
for (const c of readdirSync(data, { withFileTypes: true }).filter((d) => d.isDirectory()).map((d) => d.name)) names.push(...readdirSync(`${data}/${c}`).map((f) => `${c}/${f}`));
const parts = [];
for (const name of names.sort()) {
  if (how === "beside" && name.endsWith(".layers")) continue;
  const [bytes, head] = [readFileSync(`${data}/${name}`), Buffer.alloc(6 + Buffer.byteLength(name))];
  head.writeUInt16BE(Buffer.byteLength(name), 0);
  head.write(name, 2);
  head.writeUInt32BE(bytes.length, head.length - 4);
  parts.push(head, bytes);
}
const page = readFileSync(new URL("dist-one/index.html", import.meta.url), "utf8");
if (!page.includes("</body>")) throw new Error("dist-one/index.html: no body (vite build --mode one)");
const archive = gzipSync(Buffer.concat(parts), { level: 9 }).toString("base64");
mkdirSync(out, { recursive: true });
writeFileSync(`${out}/index.html`, page.replace("</body>", () => `<script id="data" type="text/plain">${archive}</script></body>`));
// (The font goes with its licence.)
cpSync(new URL("jost-OFL.txt", import.meta.url), `${out}/jost-OFL.txt`);
if (how === "beside") for (const name of names.filter((n) => n.endsWith(".layers"))) cpSync(`${data}/${name}`, `${out}/data/${name}`);
console.log(`${out}/index.html: ${readFileSync(`${out}/index.html`).length} bytes${how === "beside" ? ", the layers beside it" : ""}`);
