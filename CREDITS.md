# Credits and references

This is an independent educational reconstruction of the Seiko 6100A (`Cal. 61A`), not an official Seiko product. The [MIT License](LICENSE) covers the original code and documentation. It does not grant rights to Seiko trademarks or third-party materials, which remain subject to their own terms.

## Upstream project & inspiration

- [Arkham/seiko-7009](https://github.com/Arkham/seiko-7009) (MIT License, Copyright (c) 2026 Arkham and contributors) — provides the Elm + Open CASCADE (Replicad) + Three.js movement simulation, B-Rep verification harness, and studio UI architecture.
- [Mechanical Watch by Bartosz Ciechanowski](https://ciechanow.ski/mechanical-watch/) — original inspiration for the interactive horological studies and exploded views.

## Seiko 6100A / Cal. 61A technical references

Third-party PDFs and reference photographs are kept locally under git-ignored directories and are not redistributed under the MIT license:

- Seiko Basic Calibre `61A 21J` Parts List (`Catalog No. 61-00-1`), `6110A` Parts List (`61-10-1`), `6102A 21J` Parts List (`61-02-1`), and `6106A` Technical Guides (archived by My Retro Watches).
- EmmyWatch `Seiko 61A` / `6102A` movement database, Jules Borel & Cas-Ker mainspring catalogues (`0401525` / `MS-295P`), and Mizeni `6100` / `6106` specs.
- Engraving artwork in `src/marks/` uses outlines from Kim’s [f.k Kikai Chokoku](https://font.kim/) v0.320.

## Software and fonts

Third-party software retains its own licenses. See `elm.json` and `package-lock.json` for exact dependency versions.

- [Elm](https://elm-lang.org/) and [Three.js](https://threejs.org/) provide the application runtime and rendering.
- [Replicad](https://replicad.xyz/) supplies the WebAssembly bindings for [Open CASCADE](https://dev.opencascade.org/) (`replicad-opencascadejs`, LGPL-2.1-only).
- [PDF.js](https://mozilla.github.io/pdf.js/), [Lucide](https://lucide.dev/), and [Fontsource](https://fontsource.org/) (Jost, Noto Sans Display, IBM Plex Mono under SIL OFL).
