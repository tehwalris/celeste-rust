import { readFileSync } from "node:fs";
import { defineConfig } from "vite";

// Static, its URLs relative: it runs wherever it is copied, its data
// (`rewrite site`) beside it as `data/`. The font's licence goes with the font.
export default defineConfig({
  root: "v2",
  base: "./",
  build: { outDir: "dist", target: "es2022" },
  plugins: [{ name: "licence", generateBundle() { this.emitFile({ type: "asset", fileName: "assets/jost-OFL.txt", source: readFileSync("v2/jost-OFL.txt") }); } }],
});
