import { defineConfig } from "vite";

// Static, its URLs relative: it runs wherever it is copied, its data
// (`rewrite site`) beside it as `data/`.
export default defineConfig({ root: "v2", base: "./", build: { outDir: "dist", target: "es2022" } });
