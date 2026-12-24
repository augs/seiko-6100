import { assemblyDigest, readBundle, validateBundle } from "../cad/bundle.mjs";

import { loadStamps } from "./marks.js";

const cache = new Map();
let arrive;
export const arrived = new Promise((resolve) => (arrive = resolve));

async function fetchBundle(base, cacheMode) {
  const [meta, data] = await Promise.all(
    [".json", ".bin"].map(async (suffix) => {
      const response = await fetch(base + suffix, { cache: cacheMode });
      if (!response.ok) throw new Error(`CAD bundle HTTP ${response.status}`);
      return suffix === ".json"
        ? response.json()
        : new Uint8Array(await response.arrayBuffer());
    }),
  );
  return readBundle(meta, data);
}

// Both custom elements consume the active caliber's baked Open CASCADE bundle.
// Cached per bundleBase so switching between calibers is instant on revisit.
export function loadNominal(assembly, base = "./cad-nominal") {
  const entry = cache.get(base);
  if (!entry || entry.assemblyName !== assembly?.name) {
    const promise = (async () => {
      const source = import.meta.env.DEV
        ? await assemblyDigest(assembly)
        : null;
      let bundle = await fetchBundle(base, "no-cache");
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
    cache.set(base, { assemblyName: assembly?.name, promise });
    promise.then(arrive, () => {
      if (cache.get(base)?.promise === promise) cache.delete(base);
    });
  }
  return cache.get(base).promise;
}
