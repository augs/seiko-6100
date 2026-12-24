import { createHash } from "node:crypto";
import { readFileSync, rmSync } from "node:fs";
import { resolve } from "node:path";

/**
 * Content-hash `public/elm.js` into `dist/assets/elm-<hash>.js` during production
 * builds and rewrite the `<script>` tag in `dist/index.html` so mobile browsers
 * (especially iOS Safari) and CDN caches never execute a stale Elm bundle after
 * a GitHub Pages deploy.
 */
function hashElmBundle() {
  let hashedFile = null;
  let source = null;

  return {
    name: "hash-elm-bundle",
    apply: "build",
    buildStart() {
      source = readFileSync(resolve(process.cwd(), "public/elm.js"));
      const digest = createHash("sha256")
        .update(source)
        .digest("hex")
        .slice(0, 8);
      hashedFile = `assets/elm-${digest}.js`;
    },
    generateBundle() {
      this.emitFile({
        type: "asset",
        fileName: hashedFile,
        source,
      });
    },
    transformIndexHtml(html) {
      return html.replace(
        /<script\s+src="(?:\.\/|\/)?elm\.js"><\/script>/,
        `<script src="./${hashedFile}"></script>`,
      );
    },
    closeBundle() {
      try {
        rmSync(resolve(process.cwd(), "dist/elm.js"), { force: true });
      } catch {
        // Ignore if already absent.
      }
    },
  };
}

export default {
  plugins: [hashElmBundle()],
};
