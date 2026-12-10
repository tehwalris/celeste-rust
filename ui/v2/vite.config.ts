import { defineConfig } from "vite";
import { site } from "./text.ts";

// Static, its URLs relative: it runs wherever it is copied, its data
// (`rewrite site`) beside it as `data/`.
const words = { name: "words", transformIndexHtml: (html: string) => html.replace("%title%", site.title).replace("%description%", site.description) };
export default defineConfig({ root: "v2", base: "./", build: { outDir: "dist", target: "es2022" }, plugins: [words] });
