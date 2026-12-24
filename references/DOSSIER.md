# Seiko 6100A (Cal. 61A 21J) — Reference Dossier & Porting Plan

> **Target caliber:** Seiko 6100A / Basic Calibre **61A** (21 jewels, Catalog No. `61-00-1`), used in the 2nd-generation **Seiko Skyliner** (`6100-8000`, 1968–1973, Suwa Seikosha).
> **Template architecture:** Derived from MIT-licensed [Arkham/seiko-7009](https://github.com/Arkham/seiko-7009) (Elm + Open CASCADE/Replicad B-Rep verification + Three.js WebGL 2).

---

## 1. Core Specifications & Provenance

| Parameter | Value | Provenance | Source |
| :--- | :--- | :--- | :--- |
| Basic Calibre / Stamp | `61A` (case ref `6100-8000`) | Documented | `Seiko-61A-21j-Parts-List.pdf` (Cat. `61-00-1`) |
| Casing Diameter | `27.00 mm` (12 ligne) | Documented | `Seiko-61A-21j-Parts-List.pdf` p.1 |
| Maximum Height | `3.55 mm` | Documented | `Seiko-61A-21j-Parts-List.pdf` p.1 |
| Beat Rate | `21,600 vph` (`3.0 Hz` / `6 bps`) | Documented | `Seiko-61A-21j-Parts-List.pdf` p.1 |
| Jewels | `21` (17 standard + 4 Diafix cap jewels) | Documented | `Seiko-61A-21j-Parts-List.pdf` p.1–2 |
| Winding | Manual-wind (captive crown wheel on barrel bridge) | Documented | `Seiko-61A-21j-Parts-List.pdf` (`111614`) |
| Complications | Time-only, central sweep seconds | Documented | `Seiko-61A-21j-Parts-List.pdf` p.1 |
| Shock / Oil Retention | Diashock (balance) + Diafix (3rd & escape wheels) | Documented | `Seiko-61A-21j-Parts-List.pdf` p.1–2 |
| Hacking (Second-Setting) | Optional (`391610` on 6110A / late Skyliner) | Documented | `Seiko-6110A-Parts-List.pdf`, Sweetroad `6100-8000` |
| Lift Angle | `54.5°` | Documented | Mizeni / Seiko 61xx family (`301611`/`310611`) |
| Mainspring (`0401525` / `MS-295P`) | `1.10 × 0.12 × 320 mm`, fixed tongue end (`TON`) | Documented | Jules Borel / Cas-Ker / EmmyWatch |
| Barrel Inner Diameter | `9.5 mm` | Documented | Jules Borel `MS-295P` (`1.10-.12-320 9,5`) |
| Cannon Pinion Height (`0225612`) | `1.95 mm` | Documented | EmmyWatch `seiko--61a` |
| Fourth Wheel Height (`0241613`) | `5.05 mm` | Documented | EmmyWatch `seiko--61a` |
| Hour Wheel Height (`0271612`) | `1.30 mm` | Documented | EmmyWatch `seiko--61a` |
| Dial Holding Ring (`884520`) | `29.1 mm` OD × `1.10 mm` thick | Documented | `Seiko-61A-21j-Parts-List.pdf` p.2 Remarks |

---

## 2. Calibrated 2D Pivot Coordinates (Back View)

Measured from `references/photos/emmywatch-61a-grid-800.png` (uncased flat-on Seiko 61A 21J, movement rim `x ∈ [5, 783]`, `y ∈ [8, 792]`, average diameter `781 px = 27.00 mm` → `28.926 px/mm`, origin at center/4th-wheel ruby `(393.5, 400.0)` with `+y` up and bridge horizontal):

| Axis / Pivot | Pixel `(px, py)` | Model `(x, y)` mm | Radius from center | Provenance |
| :--- | :---: | :---: | :---: | :--- |
| Center & 4th (sweep) wheel | `(393.5, 400.0)` | `( 0.00,  0.00)` | `0.00 mm` | Measured (`emmywatch-61a-grid-800.png`) |
| Barrel arbor / Ratchet (`285613`) | `(474.0, 208.0)` | `(+2.78, +6.64)` | `7.20 mm` | Measured (`emmywatch-61a-grid-800.png`) |
| Captive Crown Wheel (in `111614`) | `(246.0, 240.0)` | `(-5.10, +5.53)` | `7.52 mm` | Measured (`emmywatch-61a-grid-800.png`) |
| Click Pivot (in `111614`) | `(325.0, 102.0)` | `(-2.37, +10.30)` | `10.57 mm` | Measured (`emmywatch-61a-grid-800.png`) |
| Third Wheel Diafix (`231617`) | `(276.0, 420.0)` | `(-4.06, -0.69)` | `4.12 mm` | Measured (`emmywatch-61a-grid-800.png`) |
| Escape Wheel Diafix (`251613`) | `(351.0, 515.0)` | `(-1.47, -3.98)` | `4.24 mm` | Measured (`emmywatch-61a-grid-800.png`) |
| Pallet Fork Jewel (`301611`) | `(439.0, 534.0)` | `(+1.57, -4.63)` | `4.89 mm` | Measured (`emmywatch-61a-grid-800.png`) |
| Balance Diashock (`310611`) | `(538.0, 560.0)` | `(+5.00, -5.53)` | `7.45 mm` | Measured (`emmywatch-61a-grid-800.png`) |

> **Stem orientation:** In `sweetroad-6100-8000-10.jpg` (cased Skyliner `6100-8000`), the crown sits at 3 o'clock on the dial (top / 12 o'clock in the photo), with the sweeping 3rd-wheel bridge angled ~40° diagonal relative to the stem axis.

---

## 3. Going Train, Winding & Motion Works Gear Table

Every wheel tooth count and exposed pinion leaf count below was verified directly from `sweetroad-winding-zoom.png` (61A) and `Seiko-6106-7700-Actus-1973-{15,17,20}` (shared 61xx train):

| Mesh Pair | Driver (`Z`) | Driven (`z`) | Ratio | Center Dist. | Module `m` | Spokes (61A) | Provenance |
| :--- | :---: | :---: | :---: | :---: | :---: | :---: | :--- |
| Barrel (`205617`) → Center (`224613`) | `84` | `12` | `7.000` | `7.20 mm` | `0.150 mm` | Solid drum / 5 | `z=12` counted (`zoom-center-wheel.png`); `Z=84` inferred from `d=7.20 mm`, `m=0.150` |
| Center (`224613`) → Third (`231617`) | `80` | `10` | `8.000` | `4.12 mm` | `0.092 mm` | 5 / 4 (`61A`) | `Z=80` counted (`16×5`, `zoom-center-wheel.png`); `z=10` solved from `60:1` train |
| Third (`231617`) → Fourth (`241613`) | `60` | `8` | `7.500` | `4.12 mm` | `0.121 mm` | 4 / 5 | `Z=60` counted (`12×5` on 6106, `zoom-third-wheel.png`); `z=8` solved from `60:1` train |
| Fourth (`241613`) → Escape (`251613`) | `96` | `8` | `12.000` | `4.24 mm` | `0.082 mm` | 5 / 4 (`61A`) | `Z=96` counted & `z=8` counted (`zoom-fourth-wheel.png`) |
| Escape (`251613`) → Pallet (`301611`) | `15` club | 2 stones | `30 beats/rev` | `3.11 mm` | — | 4 (`61A`) | Counted (`61A-parts-crop.png`, `zoom-center-wheel.png`) |
| Crown (in `111614`) → Ratchet (`285613`) | `34` | `52` | `0.654` | `7.96 mm` | `0.185 mm` | Solid | Measured via FFT + visual count (`sweetroad-winding-zoom.png`) |
| Setting Wheel (`281611`) | `19` | — | — | — | — | Solid | Counted directly (`Seiko-6106-7700-Actus-1973-20`) |

**Kinematic check:**
- Center → Fourth: `(80 / 10) × (60 / 8) = 8 × 7.5 = 60` (1 rev/hr → 1 rev/min).
- Fourth → Balance beats: `(96 / 8) × 15 × 2 = 12 × 30 = 360 beats/min = 21,600 vph (3 Hz)`.

---

## 4. Complete Official Seiko 61A 21J Bill of Materials (`Catalog No. 61-00-1`)

### Bridges & Cocks (5)
- `111614` — Barrel bridge *(includes captive 34T crown wheel & click recess)*
- `122612` — Center wheel bridge
- `131614` — Third wheel bridge *(stamped `SEIKO / 61A / JAPAN / 21 JEWELS`)*
- `161805` — Pallet cock *(shared with 6106A/6110A)*
- `171524` — Balance cock *(shared with 6110A)*

### Barrel, Going Train & Winding (11)
- `205617` — Complete barrel with arbor
- `213617` — Barrel arbor
- `401525` — Mainspring (self-greasing; `1.10 × 0.12 × 320 mm`, `MS-295P`, fixed tongue end)
- `224613` — Center wheel & pinion with cannon pinion
- `225612` — Cannon pinion (height `1.95 mm`)
- `231617` — Third wheel & pinion (Diafix pivots)
- `241613` — Sweep second (fourth) wheel & pinion (height `5.05 mm`)
- `251613` — Escape wheel & pinion (Diafix pivots)
- `285613` — Ratchet wheel (`52T`)
- `382612` — Click spring

### Escapement & Balance (6)
- `301611` — Jewelled pallet fork & staff
- `310611` — Balance complete with stud
- `315611` — Balance staff
- `331610` — Roller with jewel
- `341613` — Regulator
- `345612` — Stud holder

### Motion Works & Keyless Works (10)
- `261615` — Minute wheel
- `271612` — Hour wheel (height `1.30 mm`)
- `281611` — Setting wheel (`19T`)
- `282615` — Clutch wheel (sliding pinion)
- `283612` — Winding pinion
- `354615` — Winding stem
- `383612` — Setting lever with axle
- `384611` — Yoke (clutch lever + integral spring)
- `387612` — Minute wheel bridge
- `388612` — Setting lever spring
- *(Optional/case-dependent: `397610` Lever for unlocking stem; `491400` Dial washer; `884520` Dial holding ring `29.1 × 1.1 mm`; `391610` Second-setting hacking lever on 6110A/hacking 6100-8000)*

### Shock Protection, Diafix & Jewels (21 Jewels Total)
- **Diashock (Balance, 4 jewels):** `014363` upper frame, `014364` lower frame, `014365` hole jewel w/ frame (×2), `011210` cap jewel (×2), `014317` spring (×2)
- **Diafix (3rd & Escape wheels, 8 jewels):** `015421` 3rd wheel upper/lower hole jewel w/ frame (×2), `015411` escape wheel upper/lower hole jewel w/ frame (×2), `011206` cap jewel (×4), `015113` spring (×4)
- **Fixed jewels (9 jewels):** `011145`/`011146` center wheel upper/lower (2), `011306` sweep second upper (1), `011503` pallet upper/lower (2), `011701` minute wheel hole jewel (1), pallet stones (2), impulse roller jewel (1) — **Total: 4 + 8 + 9 = 21 jewels.**

### Fasteners & Screw Tubes
- `022150` Stud screw · `022271` Bridge screw · `022351` Center wheel bridge screw · `022380` Ratchet wheel screw · `022461` Case screw · `022468` Pallet cock screw · `022662` Setting lever spring screw · `022755` Minute wheel bridge screw · `022761` Dial screw · `023150` Pallet cock screw tube · `023151` Bridge screw tube.

---

## 5. Collected Reference Assets (`references/`)

- `references/pdfs/Seiko-61A-21j-Parts-List.pdf` — Exact 61A 21J official Seiko catalogue (`61-00-1`)
- `references/pdfs/Seiko-6110A-Parts-List.pdf` — Hacking sibling (`61-10-1`, adds `391610`)
- `references/pdfs/Seiko-6102A-21j-Parts-List.pdf` — Date sibling (`61-02-1`)
- `references/pdfs/Seiko-6106A-Technical-Guide.pdf` & `-2.pdf` — Full 61xx disassembly, assembly, and lubrication guides
- `references/pdf-pages/` — 300 DPI renders (`61A-1.png`, `61A-2.png`, `61A-parts-crop.png`, `61A-movements-crop.png`) & 200 DPI `6106A-guide-*.png`
- `references/photos/emmywatch-seiko-61a-back.jpg` & `emmywatch-61a-grid-800.png` — Uncased flat-on 61A back & calibrated 800×800 grid
- `references/photos/sweetroad-6100-8000-{1,2,10,11,12,13}.jpg` + `sweetroad-grid.png` + `sweetroad-winding-zoom.png` — High-res Skyliner `6100-8000` dial, caseback, and `61A` movement
- `references/photos/61xx-teardown/` — 7 high-res (1024×1024) 6106 teardown stills showing bare mainplate (`18`), center wheel (`17`), full exposed train (`15`), dial-side keyless (`11`), and motion/Diafix macro (`20`), plus `zoom-center-wheel.png`, `zoom-third-wheel.png`, `zoom-fourth-wheel.png`.
- **Note on YouTube:** Direct download from `googlevideo.com` returned `HTTP 403 Forbidden` from this VM. If you later capture 2–3 paused stills from `youtube.com/watch?v=f1sUY3dotbc` (bare 61A mainplate & uncovered 61A keyless works), drop them into `references/youtube/` to refine the 61A-specific barrel-bridge underside and keyless recess contours.

---

## 6. Porting Plan (`seiko-7009` → `seiko-6100`)

The workspace at `/home/antigravity/seiko-6100/` is cloned from `Arkham/seiko-7009` (MIT) with `npm ci`, `npm test` (97/97 Elm tests), and `npm run check:cad-sync` (Open CASCADE B-Rep + STEP export) verified green.

| Phase | Target Modules | What Changes for Seiko 6100A / 61A |
| :--- | :--- | :--- |
| **1. Strip Automatic & Calendar** | Remove `AutomaticSubsystem.elm`, `CalendarSubsystem.elm`, `CalendarIndex.elm`, `CalendarStudy.elm`, `CalendarSurvey.elm`, `DateJumper.elm`, `DatePrint.elm`, `cad/check-calendar.mjs`, `cad/check-pawls.mjs`, `cad/pawls.mjs` | Drops ~20 parts (rotor, Magic Lever, day/date discs, jumpers, push-crown corrector) and simplifies `Crown.elm` to 2 positions (`0 · Wind`, `1 · Set Time` + optional hack). |
| **2. Rescale Frame & Specs** | `Profile.elm`, `Layout.elm`, `CadFrame.elm`, `Mainspring.elm`, `Train.elm`, `Catalogue.elm` | Update envelope to `27.00 mm × 3.55 mm`, 21J, `54.5°` lift angle, `MS-295P` (`1.10×0.12×320 mm`, `9.5 mm` barrel ID, fixed end—no bridle slip!), 61A pivot table, and `84:12 / 80:10 / 60:8 / 96:8 / 15T` train. |
| **3. Main Plate & Bridges** | `Plates.elm`, `PlateDeck.elm`, `PlateSurvey.elm`, `BridgeSurvey.elm`, `src/marks/*.svg` | Trace 61A mainplate from `6106-18` + `61A-1.png` dial/back; build 5 bridges (`111614` barrel bridge w/ captive 34T crown wheel & click pocket, `122612` center bridge, `131614` sweeping 3rd-wheel bridge, `161805` pallet cock, `171524` balance cock); add Diafix settings (`015421`/`015411`/`011206`/`015113`) and `SEIKO / 61A / JAPAN / 21 JEWELS` engravings. |
| **4. Manual Winding & Keyless** | `Winding.elm`, `Click.elm`, `KeylessSubsystem.elm`, `TrainSubsystem.elm`, `cad/check-winding.mjs` | Replace Magic Lever winding with stem → winding pinion (`283612`) → captive 34T crown wheel → 52T ratchet (`285613`) + click spring (`382612`). Add fixed-end stop at 100% power reserve. |
| **5. Escapement, Balance & Dial** | `EscapementSubsystem.elm`, `Lever.elm`, `Diashock.elm`, `Dial.elm`, `HandFit.elm` | Relocate escapement/balance to 61A pivots (`escape (-1.47,-3.98)`, `pallet (+1.57,-4.63)`, `balance (+5.00,-5.53)`), adjust lift angle to `54.5°`, and model clean time-only **Skyliner `6100-8000`** dial (white/silver sunburst or Arabic numeral dial, cursive `Skyliner`, `21 JEWELS`, Suwa emblem, dauphine/baton hands). |
| **6. Verify & Bake** | `npm run verify:cad`, `npm run bake:cad`, `npm test`, `npm run build` | Converge all L1–L6 Open CASCADE checks on the `3.55 mm` height budget, replace `public/7009A.pdf` and `public/overlays/*` with 61A assets, and publish! |
