import { defineConfig, type Plugin } from "vite";
import { site } from "./text.ts";

// Static, its URLs relative: it runs wherever it is copied, its data
// (`rewrite site`) beside it as `data/`. `--mode one`: ONE FILE (dist-one), its
// script (the video's too), style and font inside it, for `one.mjs` to put a
// public folder's data in.
const words = { name: "words", transformIndexHtml: (html: string) => html.replace("%title%", site.title).replace("%description%", site.description) };

/** The bundle's script and style into the page, out of the bundle. */
const inside: Plugin = {
  name: "inside",
  enforce: "post",
  // (After Vite's own: it fills in the imports' preloads there.)
  generateBundle: { order: "post", handler(_, bundle) {
    const page = bundle["index.html"];
    if (page?.type !== "asset") throw new Error("no page in the bundle");
    let html = String(page.source);
    for (const [name, file] of Object.entries(bundle)) {
      if (name === "index.html") continue;
      const tag = new RegExp(`<(script|link)[^>]*(src|href)="\\./${name.replace(/[.]/g, "\\.")}"[^>]*>(</script>)?`);
      if (file.type === "chunk") html = html.replace(tag, () => `<script type="module">${file.code.replaceAll("</script", "<\\/script")}</script>`);
      else if (name.endsWith(".css")) html = html.replace(tag, () => `<style>${file.source}</style>`);
      else throw new Error(`${name}: a file the page would need beside it`);
      delete bundle[name];
    }
    if (/(src|href)="\.\//.test(html)) throw new Error("the page still loads a file beside it");
    page.source = html;
  } },
};

export default defineConfig(({ mode }) => ({
  root: "v2",
  base: "./",
  build:
    mode === "one"
      ? { outDir: "dist-one", target: "es2022", assetsInlineLimit: Number.MAX_SAFE_INTEGER, rollupOptions: { output: { inlineDynamicImports: true } } }
      : { outDir: "dist", target: "es2022" },
  plugins: mode === "one" ? [words, inside] : [words],
}));
