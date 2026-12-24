import initOC from "replicad-opencascadejs";
import wasmUrl from "replicad-opencascadejs/wasm?url";
import { moveSolid } from "../cad/drive.mjs";
import {
  posedDateJumper,
  posedReturns,
  posedYoke,
  posedJumper,
} from "../cad/returns.mjs";
import {
  buildShapes,
  buildSolid,
  exportStep,
  verifyAssembly,
} from "../cad/kernel.mjs";

let ocPromise = null;
let lastShapes = null;
let lastKey;

function getOC() {
  if (!ocPromise) {
    ocPromise = initOC({
      locateFile: (file) => (file.endsWith(".wasm") ? wasmUrl : file),
    });
  }
  return ocPromise;
}

self.onmessage = async (event) => {
  const { type, id, assembly, drive, key } = event.data;
  try {
    const oc = await getOC();
    if (type === "verify") {
      const result = await verifyAssembly(oc, assembly, {
        tessellate: true,
        runDynamic: true,
        collectShapes: true,
      });
      lastShapes = result.shapes;
      lastKey = key;
      const transfer = [];
      for (const m of Object.values(result.meshes)) {
        if (m.submeshes) {
          for (const sm of m.submeshes) {
            transfer.push(sm.positions.buffer, sm.indices.buffer);
          }
        } else {
          transfer.push(m.positions.buffer, m.indices.buffer);
        }
      }
      for (const im of result.interferenceMeshes) {
        transfer.push(im.positions.buffer, im.indices.buffer);
      }
      self.postMessage(
        {
          type: "verified",
          job: "verify",
          id,
          report: result.report,
          meshes: result.meshes,
          interferenceMeshes: result.interferenceMeshes,
        },
        transfer,
      );
    } else if (type === "export-step") {
      // The UI exports only verified assemblies; the solids are all it needs.
      if (!lastShapes || !key || lastKey !== key) {
        if (!assembly) {
          throw new Error("Run CAD verification before exporting STEP.");
        }
        lastShapes = buildShapes(oc, assembly);
        lastKey = key;
      }
      const posed = lastShapes.map((shape, i) => {
        const part = assembly.parts[i];
        if (
          part.id === "day-return-springs" &&
          drive?.motions["spring-a"]?.radians
        )
          return posedReturns(oc, buildSolid, assembly.parts, drive.motions);
        if (part.id === "day-jumper" && drive?.motions["weekday-tip"])
          return posedJumper(
            oc,
            buildSolid,
            part,
            drive.motions["weekday-tip"].translation,
          );
        const joint = drive?.motions[part.id];
        if (part.id === "date-jumper" && joint?.radians)
          return posedDateJumper(oc, buildSolid, part, joint.radians);
        if (part.id === "yoke" && joint?.radians)
          return posedYoke(oc, buildSolid, part, joint);
        if (
          part.id === "date-driving-wheel" &&
          joint &&
          drive.motions["date-pin"]?.radians !== joint.radians
        ) {
          const body = part.solid.solid;
          const items = body.items.map((item) => {
            const motion = drive.motions[item.role];
            return motion
              ? {
                  op: "transform",
                  x: 0,
                  y: 0,
                  z: 0,
                  rz: motion.radians - joint.radians,
                  solid: item,
                }
              : item;
          });
          shape = buildSolid(oc, { ...part.solid, solid: { ...body, items } });
        }
        return moveSolid(oc, shape, part, joint);
      });
      const step = exportStep(oc, posed);
      self.postMessage({ type: "step", job: "export", id, step });
    }
  } catch (err) {
    self.postMessage({
      type: "error",
      job: type === "export-step" ? "export" : "verify",
      id,
      message: err?.message || String(err),
    });
  }
};
