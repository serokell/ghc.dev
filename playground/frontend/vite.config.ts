import { defineConfig, type Plugin } from "vite";
import { svelte } from "@sveltejs/vite-plugin-svelte";

// The page paints before the app's script arrives: the styles are inlined
// (compressed, they are smaller than a request's headers), and the script
// is downloaded by loadApp in index.html, which shows its progress.
function inlineShell(): Plugin {
  return {
    name: "inline-shell",
    apply: "build",
    enforce: "post",
    generateBundle(_, bundle) {
      const html = bundle["index.html"];
      if (html?.type !== "asset") throw new Error("inline-shell: no index.html");
      let source = String(html.source);
      source = source.replace(/<link rel="stylesheet" crossorigin href="\.\/([^"]+\.css)">/g, (_, file) => {
        const css = bundle[file];
        if (css?.type !== "asset") throw new Error(`inline-shell: no ${file}`);
        delete bundle[file];
        return `<style>${css.source}</style>`;
      });
      const found: { entry?: string } = {};
      source = source.replace(/<script type="module" crossorigin src="\.\/([^"]+\.js)"><\/script>/, (_, file) => {
        found.entry = file;
        return "";
      });
      // loadApp downloads the chunks the entry imports too.
      source = source.replace(/\s*<link rel="modulepreload" crossorigin href="[^"]+">/g, "");
      const files = new Map<string, number>();
      const add = (file: string) => {
        const chunk = bundle[file];
        if (chunk?.type !== "chunk") throw new Error(`inline-shell: no ${file}`);
        if (files.has(file)) return;
        files.set(file, new TextEncoder().encode(chunk.code).length);
        chunk.imports.forEach(add);
      };
      if (!found.entry) throw new Error("inline-shell: no entry script");
      add(found.entry);
      const call = `loadApp(${JSON.stringify(Object.fromEntries([...files].map(([f, n]) => [`./${f}`, n])))})`;
      html.source = source.replace("</body>", `<script>${call}</script>\n  </body>`);
    },
  };
}

export default defineConfig({
  plugins: [svelte(), inlineShell()],
  // Relative asset paths, so the build works under /playground/ or anywhere else.
  base: "./",
});
