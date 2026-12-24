# Seiko 6100A (Cal. 61A) in Elm and Open CASCADE CAD

An interactive 3D mechanical reconstruction of the manual-winding **Seiko 6100A / Basic Calibre 61A** (21 jewels, 21,600 vph, `27.00 × 3.55 mm`, Skyliner `6100-8000`) built in **Elm**, verified with **Open CASCADE (Replicad WebAssembly)**, and rendered with **Three.js**.

This repository is forked from the MIT-licensed architecture of [Arkham/seiko-7009](https://github.com/Arkham/seiko-7009).

## Current Status (Phase 0 Scaffold)

- **Reference Dossier & Spec:** See [`references/DOSSIER.md`](references/DOSSIER.md) and [`references/seiko-6100a-spec.json`](references/seiko-6100a-spec.json) for the complete official `61A 21J` Bill of Materials (`Catalog No. 61-00-1`), calibrated 2D pivot coordinates, verified going-train & winding gear counts (`84:12`, `80:10`, `60:8`, `96:8`, `15T` escape, `34:52` crown-to-ratchet, `19T` setting wheel), mainspring specs (`0401525` / `MS-295P`), and subsystem porting roadmap.
- **Clean Engine Scaffold:** Third-party non-MIT 7009A assets (`public/7009A.pdf` and `public/overlays/*`) have been removed. The Elm/Open CASCADE/Three.js engine currently retains the baseline 7009A geometry modules as the starting point for Phase 1–6 porting to the 6100A.

## Run locally

**With npm** (Node.js 22.13 or newer):

```sh
npm ci
npm test
npm run dev
```

After editing Elm, run `npm run elm` to recompile. Run `npm run verify:cad` to verify all B-Rep solids, stack heights, clearances, and dynamic poses in Open CASCADE.

## Other stuff

[Reference Dossier](references/DOSSIER.md) · [Contributing](CONTRIBUTING.md) · [Credits](CREDITS.md) · [MIT License](LICENSE)
