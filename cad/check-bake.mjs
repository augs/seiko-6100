import assert from "node:assert/strict";
import initOC from "replicad-opencascadejs";
import { bakePool, hash } from "./bake-workers.mjs";
import {
  buildShapes,
  escapementStatus,
  exportStep,
  verifyAssembly,
} from "./kernel.mjs";

const assembly = {
  parts: [0, 1.5, 4].map((x, i) => ({
    id: "post-" + i,
    densityGcm3: 8,
    solid: { op: "cylinder", x, y: 0, zMin: 0, radius: 1, height: 1, bore: 0 },
  })),
  rules: [1, 2].map((i) => ({
    partA: "post-0",
    partB: "post-" + i,
    kind: { type: "running-clearance", minMm: 1, maxMm: 3 },
  })),
  stackChecks: [],
  drivePoses: [],
  maxHeightMm: 5,
};

const options = { runDynamic: false };
const oc = await initOC();
const serial = await verifyAssembly(oc, assembly, options);
assert.deepEqual(
  serial.report.pairs.map((p) => p.status),
  ["fail", "pass"],
);
assert.equal(serial.interferenceMeshes.length, 1);

function compare({ meshes, report, interferenceMeshes }) {
  assert.deepEqual(meshes, serial.meshes);
  assert.deepEqual(report.parts, serial.report.parts);
  assert.deepEqual(report.pairs, serial.report.pairs);
  assert.deepEqual(interferenceMeshes, serial.interferenceMeshes);
}

process.env.CAD_WORKERS = "2";
const memo = { hash, parts: new Map(), pairs: new Map() };
const pool = bakePool(assembly, memo, false);
try {
  compare(
    await verifyAssembly(null, assembly, {
      ...options,
      memo,
      dispatch: pool.dispatch,
    }),
  );
} finally {
  await pool.close();
}
assert.equal(memo.parts.size, 3);
assert.equal(memo.pairs.size, 2);
compare(await verifyAssembly(oc, assembly, { ...options, memo }));

await assert.rejects(
  verifyAssembly(oc, {
    ...assembly,
    rules: [{ ...assembly.rules[0], partB: "post-9" }],
  }),
  /Mating rules name missing parts: post-0 \/ post-9/,
);

// The in-app STEP export writes every solid of the assembly.
const step = exportStep(oc, buildShapes(oc, assembly));
assert.ok(step.startsWith("ISO-10303-21;"), "Not a STEP file");
assert.equal(step.match(/MANIFOLD_SOLID_BREP/g)?.length, assembly.parts.length);

// Measured checks read the built solids, so they fail when geometry moves.
const measured = await verifyAssembly(
  oc,
  {
    ...assembly,
    measuredChecks: [
      {
        id: "gap",
        measure: { gap: ["post-0", "post-2"] },
        minMm: 1.9,
        maxMm: 2.1,
      },
      { id: "floor", measure: { floor: "post-1" }, minMm: 0.5, maxMm: 1 },
    ],
  },
  options,
);
assert.deepEqual(
  measured.report.stack.map((c) => [
    c.id,
    c.status,
    Math.round(c.actualMm * 1000) / 1000 + 0,
  ]),
  [
    ["gap", "pass", 2],
    ["floor", "fail", 0],
  ],
);
await assert.rejects(
  verifyAssembly(oc, {
    ...assembly,
    measuredChecks: [{ id: "lost", measure: { floor: "post-9" } }],
  }),
  /Measured checks name missing parts: lost/,
);

// Each pose states which interfaces carry load. A missing roller contact
// fails even when nothing collides.
const gap = (minDistanceMm) => ({ minDistanceMm, overlapVolumeMm3: 0 });
const impulse = {
  expectEscapeForkContact: true,
  expectForkBalanceContact: true,
};
const lock = { expectEscapeForkContact: true, expectForkBalanceContact: false };
assert.deepEqual(
  [
    escapementStatus(impulse, gap(0.006), gap(0.006)),
    escapementStatus(impulse, gap(0.006), gap(0.035)),
    escapementStatus(lock, gap(0.006), gap(0.035)),
    escapementStatus(lock, gap(0.006), gap(0.001)),
  ].map((r) => r.status),
  ["pass", "fail", "pass", "fail"],
);
console.log(
  "Serial, parallel and cached CAD meshes and fits agree; rules, measured checks, contacts and STEP export work.",
);
