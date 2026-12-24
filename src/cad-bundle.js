import { assemblyDigest, readBundle, validateBundle } from "../cad/bundle.mjs";

import { loadStamps } from "./marks.js";
let loaded;
let arrive;
export const arrived = new Promise((resolve) => (arrive = resolve));

async function fetchBundle(base, cache) {
  const [meta, data] = await Promise.all(
    [".json", ".bin"].map(async (suffix) => {
      const response = await fetch(base + suffix, { cache });
      if (!response.ok) throw new Error(`CAD bundle HTTP ${response.status}`);
      return suffix === ".json"
        ? response.json()
        : new Uint8Array(await response.arrayBuffer());
    }),
  );
  return readBundle(meta, data);
}

// Both custom elements consume this exact bundle. Never substitute the
// illustrative geometry if an Elm build and the mesh asset disagree.
// Every view passes the same Elm constant, so identity decides reuse.
export function loadNominal(assembly) {
  if (loaded?.assembly !== assembly) {
    const promise = (async () => {
      // The build checked this bundle against the Elm geometry. Browsers
      // only need the digest to find a development preview, and Safari's
      // maths library would compute a different one from the same code.
      const source = import.meta.env.DEV
        ? await assemblyDigest(assembly)
        : null;
      let bundle = await fetchBundle("./cad-nominal", "no-cache");
      if (import.meta.env.DEV && source !== bundle.source) {
        bundle = await fetchBundle(
          `/elm-stuff/cad-progress-${source}`,
          "no-store",
        );
        if (
          bundle.source !== source ||
          bundle.report ||
          assembly.parts.some((p) => !bundle.meshes[p.id])
        )
          throw Error("Stale CAD preview");
        if (!document.querySelector("#cad-progress")) {
          const badge = document.createElement("div");
          badge.id = "cad-progress";
          badge.style.cssText =
            "position:fixed;bottom:6px;right:8px;color:#efd087;background:#191b21;padding:4px 9px;font:11px sans-serif;z-index:99;pointer-events:none";
          badge.textContent = "CAD preview · verification pending";
          document.body.append(badge);
        }
        await loadStamps();
      } else
        await Promise.all([
          validateBundle(bundle, assembly, source),
          loadStamps(),
        ]);
      return bundle;
    })();
    loaded = { assembly, promise };
    promise.then(arrive, () => {
      if (loaded?.promise === promise) loaded = undefined;
    });
  }
  return loaded.promise;
}
