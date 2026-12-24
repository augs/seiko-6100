# Adding a New Caliber (Mechanical or Quartz)

This studio is built around a reusable multi-caliber registry in [`src/Caliber.elm`](../src/Caliber.elm) and a multi-caliber Open CASCADE CAD baking pipeline in [`cad/bake.mjs`](../cad/bake.mjs).

Every registered caliber gets:
- Interactive 3D WebGL stage (`Dial`, `Back`, `Exploded`) with per-caliber baked meshes
- Interactive **Service** tab (`Disassembly` + `Reassembly & Oiling`) with 3D hazard/oil beacons, Lift-out / Drop-in sliders, Train/Dial camera auto-flip, and independent `localStorage` checklist persistence
- Deep-linkable URLs (`?caliber=<id>&tab=service`)
- Capability-gated specialist tabs (`Escapement`, `Meshing`, `CAD`)

---

## Architecture Contract

A caliber is defined by a `Caliber.Spec` record registered in `Caliber.all`:

```elm
type DriveKind
    = Mechanical
        { winding : WindingKind
        , shock : String
        , hacking : Bool
        }
    | Quartz
        { freqHz : Int
        , powerSource : String
        , stepIntervalSec : Float
        }
```

Capabilities automatically adapt the UI:
- **`isQuartz = True`**: switches the header badge to `QUARTZ`, hides the mechanical mainspring power-reserve meter, and hides mechanical-only exploded studies (`Diashock`, `Fit escapement`).
- **`hasEscapementBench = False`**: hides the `Escapement` tab.
- **`hasGearMeshing = False`**: hides the `Meshing` tab.
- **`hasCadVerify = True`**: enables the `CAD` X-ray/section-plane viewer using the caliber's baked bundle.

---

## 4-Step Checklist to Add a Caliber

### 1. Create `src/Caliber<Code>.elm`
Export:
- `assembly : Cad.Assembly` — Open CASCADE solid definitions (`Prism`, `Cylinder`, `Revolve`, `Fuse`, `Cut`, `Transform`) with unique `id` and `catalogueStep` numbers.
- `catalogue : List Catalogue.Entry` — part numbers, sidebar group IDs, and descriptions.
- `layers : List ( Int, Float, List Node )` and `pigment : Int -> Int` — exploded Z-order and illustration colors.
- `lubricationPoints : List Lubrication.Spot` — Moebius/OEM oil points (`Light9010`, `MediumHP1300`, `Escapement9415`, `Grease9504`, `Braking8217`, `Dry`) anchored to 3D CAD `(x, y, z)` coordinates.
- `disassemblyPhases` / `disassemblySteps` — teardown steps with 3D hazard beacons (`TensionHazard`, `SpringLaunch`, `DelicatePart`, `CleaningNote`, `EsdHazard`).
- `reassemblyPhases` / `reassemblySteps` — reassembly order referencing `spotIds` from `lubricationPoints`.

### 2. Register in `src/Caliber.elm` and `src/main.js`
- Add your `Spec` record to `Caliber.all` with `bundleBase = "./calibers/<id>/cad-nominal"`.
- Add `"<id>"` to `CALIBER_IDS` in [`src/main.js`](../src/main.js) so checklists hydrate from `localStorage`.

### 3. Bake Open CASCADE CAD Meshes
```bash
npm run bake:cad -- --caliber=<id>
```
`cad/bake.mjs` reads `CaliberExport.elm`, tessellates all parts via Open CASCADE, verifies clearances, and writes `public/calibers/<id>/cad-nominal.{json,bin}`.

### 4. Verify with Unit Tests
`tests/ServiceTest.elm` automatically loops over `Caliber.all` to assert:
- Contiguous `1..N` step numbering for both Disassembly and Reassembly
- 100% part coverage across all `0 :: catalogueNumbers`
- Every `spotId` referenced in Reassembly exists in `lubricationPoints`

```bash
npm test && npm run check:cad-sync && npm run build
```

---

## Quartz Blueprint: Citizen Cal. A710 (Eco-Drive Solar Quartz)

When adding a quartz movement such as the **Citizen A710** (Eco-Drive solar analog quartz with MT920 / `295-56` rechargeable cell and date display):

1. **Simplified 3D Block CAD (`src/CaliberCitizenA710.elm`)**:
   - **Main plate & plastic insulator** (`step 0`)
   - **Solar cell assembly** under the translucent dial (`step 2/3`)
   - **Rechargeable cell (`295-56` / MT920) + cell clamp & screw** (`step 26`)
   - **Circuit block / PCB with quartz crystal & AC reset pad** (`step 27`)
   - **Coil block** (ultra-fine copper windings — mark with `EsdHazard`!) (`step 28`)
   - **Magnetic stator & 2-pole stepping rotor** (`step 31`)
   - **Train wheel bridge & low-torque quartz gear train** (5th, 4th, 3rd, center wheels) (`step 38..49`)
   - **Calendar & keyless works** (date dial, jumper, setting wheel, stem) (`step 12..55`)
2. **Drive & Capabilities**:
   ```elm
   drive = Quartz { freqHz = 32768, powerSource = "Eco-Drive Solar · MT920 (295-56)", stepIntervalSec = 1.0 }
   capabilities =
       { hasEscapementBench = False
       , hasGearMeshing = False
       , hasCadVerify = True
       , hasAutoWinding = False
       , hasDayDate = False
       , hasHacking = True
       , isQuartz = True
       }
   ```
3. **Quartz Service & Lubrication Highlights**:
   - **Disassembly**: Always remove the rechargeable MT920 cell (`295-56`) **first** with **plastic/brass non-conductive tweezers** (`EsdHazard`), never let metal tweezers slip near the coil block windings (`EsdHazard`), and keep the magnetic stepping rotor away from steel dust (`DelicatePart`).
   - **Lubrication**: Ultra-light `Light9010` on rotor/train pivots (minimal quantity — quartz stepping torque is tiny!), `Grease9504` on keyless setting lever & date jumper, and strict `Dry` zones on the PCB, coil block, stator gap, battery contacts, and solar cell leads.
   - **Reassembly**: Seat magnetic rotor cleanly in the stator bore, verify zero magnetic debris, install circuit & MT920 cell, perform **all-reset (AC pad to `+`)**, and verify 1-second stepping pulses.
