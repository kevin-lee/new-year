import { defineConfig } from "vite";
import basicSsl from "@vitejs/plugin-basic-ssl";
import scalaJSPlugin from "@scala-js/vite-plugin-scalajs";

// Each browser that can draw the card can read WOFF2. Without the older WOFF files, the site has half as many font files.
const onlyWoff2 = {
  name: "only-woff2",
  enforce: "post",
  generateBundle(_, bundle) {
    for (const [name, file] of Object.entries(bundle)) {
      if (name.endsWith(".woff")) delete bundle[name];
      else if (name.endsWith(".css"))
        file.source = file.source.toString().replace(/,\s*url\([^)]*\.woff\)\s*format\((["']?)woff\1\)/g, "");
    }
  },
};

// A phone keeps its screen on only for a page with HTTPS. The certificate is made on this computer, so the phone warns once.
const forPhone = process.env.npm_lifecycle_event === "dev:phone";

export default defineConfig({
  plugins: [scalaJSPlugin({ projectID: "web" }), onlyWoff2, ...(forPhone ? [basicSsl()] : [])],
  // Relative base: the site works at the custom domain and at the GitHub Pages project path.
  base: "./",
  // Both servers can run at the same time, so each one has its own folder for its files.
  cacheDir: forPhone ? "node_modules/.vite-phone" : "node_modules/.vite",
  publicDir: "static/public",
  build: {
    outDir: "dist",
    // `card.html` is the page of the links for LinkedIn and Discord (see README.md).
    rolldownOptions: { input: ["index.html", "card.html"] },
    // 8 % smaller than with esbuild, and the visitor waits for the whole script.
    minify: "terser",
    terserOptions: { module: true, compress: { passes: 2 } },
  },
});
