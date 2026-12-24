import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import * as T from "three";
import { readBundle, validateBundle } from "./bundle.mjs";
import { loadElmExport } from "./elm.mjs";
import { checkCalendar } from "./check-calendar.mjs";
import { checkEngraving } from "./check-engraving.mjs";
import { checkWinding } from "./check-winding.mjs";
import { checkPawls } from "./check-pawls.mjs";
import { checkFasteners } from "./fasteners.mjs";
import { packRibbon } from "../src/spring-pack.js";
import { CadMeshes, flex } from "../src/cad-meshes.js";

const views = await loadElmExport("ViewExport");
const [layout, data] = [".json", ".bin"].map((suffix) => {
  const asset = readFileSync("public/cad-nominal" + suffix);
  if (process.argv.includes("--dist"))
    assert.ok(
      asset.equals(readFileSync("dist/cad-nominal" + suffix)),
      "Dist has a stale CAD bundle",
    );
  return asset;
});
const bundle = await readBundle(JSON.parse(layout), data);
for (const source of [views.watch.cad, views.bench.cad, views.inspection])
  await validateBundle(bundle, source);
console.log(
  `Magic Lever contact checked at ${checkPawls(views)} rotor positions.`,
);
console.log(`Calendar indexing checked at ${checkCalendar(views)} positions.`);
checkEngraving(views.inspection, bundle);
await checkWinding(views);
console.log(
  "Engraving coverage, arbor eye, rotor alignment, bearing retention and dial cams verified.",
);
const pieces = Object.values(bundle.meshes).flatMap(
  (mesh) => mesh.submeshes ?? [mesh],
);
const bytes = (a) => Buffer.from(a.buffer, a.byteOffset, a.byteLength);

function checkDatePrint(layers) {
  const print = layers
    .find((layer) => layer.key === "12")
    .children.find((child) => child.children);
  const dates = print.children.find((child) => child.name === "date").children;
  assert.equal(dates.length, 31);
  for (const [i, date] of dates.entries()) {
    const bounds = new T.Box2();
    const shapes = [];
    function measure(node, parent) {
      const [x, y] = node.position ?? [0, 0];
      const [sx, sy] = node.scale ?? [1, 1];
      const local = new T.Matrix3()
        .makeTranslation(x, y)
        .multiply(new T.Matrix3().makeRotation(node.rotation?.[2] ?? 0))
        .multiply(new T.Matrix3().makeScale(sx, sy))
        .premultiply(parent);
      if (node.path) {
        shapes.push(node);
        for (const point of node.path)
          bounds.expandByPoint(new T.Vector2(...point).applyMatrix3(local));
      }
      for (const child of node.children ?? []) measure(child, local);
    }
    // Turn each number into the window and check both the disc and bezel edges.
    const radius = Math.hypot(...date.position);
    for (const digit of date.children)
      measure(digit, new T.Matrix3().makeTranslation(radius, 0));
    const { min, max } = bounds;
    assert.ok(
      min.x > 6.5 && max.x < 8.32 && min.y > -0.6 && max.y < 0.6,
      `Date ${i + 1} touches the frame`,
    );
    if (i > 0 && i < 9)
      assert.ok(max.x - min.x > 1.2, `Narrow single date ${i + 1}`);
    if (i % 10 === 7)
      assert.ok(
        shapes.some((s) => s.holes.length === 2),
        "Eight must have two counters",
      );
  }
}

checkDatePrint(views.watch.layers);

function checkSpring(entry, reference) {
  const { mesh, origin, role } = entry;
  const p = mesh.geometry.attributes.position;
  const radius = (a, i) => Math.hypot(a[i] - origin.x, a[i + 1] - origin.y);
  if (role === "mainspring") {
    const barrel = views.inspection.parts.find(
      (part) => part.id === "barrel-complete",
    ).solid;
    const arbor = barrel.solid.items.find(
      (item) => item.role === "arbor",
    ).solid;
    const shoulder = arbor.base.items[0].tools[0].outline;
    const seat = shoulder.filter(([x, y]) => Math.hypot(x, y) < 1.7);
    const start = Math.atan2(seat[0][1], seat[0][0]);
    const end = Math.atan2(seat.at(-1)[1], seat.at(-1)[0]);
    assert.ok(
      end - start > Math.PI * 0.8,
      "Short arbor relief would kink the inner coil",
    );
    const cutRadius = (angle) => {
      if (angle < start || angle > end) return 1.7;
      const t = ((angle - start) * (seat.length - 1)) / (end - start);
      const i = Math.min(seat.length - 2, Math.floor(t));
      return (
        Math.hypot(...seat[i]) * (1 - (t - i)) +
        Math.hypot(...seat[i + 1]) * (t - i)
      );
    };
    for (const pack of views.packs) {
      packRibbon(mesh, origin, pack);
      let change = 0;
      for (let i = 0; i < reference.length; i += 3) {
        const r = radius(p.array, i);
        const theta =
          Math.atan2(p.array[i + 1] - origin.y, p.array[i] - origin.x) -
          barrel.rz;
        const a = Math.atan2(Math.sin(theta), Math.cos(theta));
        const hub = cutRadius(a);
        if (radius(reference, i) < 1.7)
          assert.ok(
            Math.hypot(
              p.array[i] - reference[i],
              p.array[i + 1] - reference[i + 1],
            ) < 1e-5,
            "Mainspring tail moved off the shoulder",
          );
        assert.ok(
          r > hub && r < 5.15,
          "Ribbon escaped the barrel or penetrated the arbor",
        );
        change = Math.max(change, Math.abs(r - radius(reference, i)));
      }
      if (pack.current.turns === pack.reference.turns)
        assert.deepEqual(p.array, reference);
      else assert.ok(change > 0.25, "Reserve did not move the packs");
    }
  } else if (role === "hairspring") {
    for (const angle of [-4.36, 4.36]) {
      flex(mesh, origin, angle);
      let outer = 0;
      for (let i = 0; i < reference.length; i += 3) {
        const r = radius(reference, i);
        if (r > 3)
          assert.ok(
            Math.abs(p.array[i] - reference[i]) +
              Math.abs(p.array[i + 1] - reference[i + 1]) <
              1e-5,
            "Terminal moved off the stud",
          );
        if (r > 2.4 && r < 2.65)
          outer = Math.max(outer, Math.abs(radius(p.array, i) - r));
      }
      assert.ok(outer > 0.07, "Outer coils did not breathe");
    }
    flex(mesh, origin, 0);
    assert.deepEqual(p.array, reference);
  }
}

// Probe the tessellated faces, not just the nominal dimensions in Elm.
function checkReductionWheel({ mesh, origin }) {
  const ray = new T.Raycaster();
  const height = (radius, angle) => {
    ray.set(
      new T.Vector3(
        origin.x + radius * Math.cos(angle),
        origin.y + radius * Math.sin(angle),
        4,
      ),
      new T.Vector3(0, 0, -1),
    );
    return ray.intersectObject(mesh, false)[0].point.z;
  };
  for (let i = 0; i < 64; i++) {
    const angle = (i * Math.PI) / 32;
    const rim = height(2.55, angle),
      web = height(1.45, angle);
    assert.ok(
      Math.abs(rim - web - 0.095) < 0.0001,
      "514 002 lost its recessed web",
    );
    assert.ok(
      Math.abs(height(2, angle) - web) < 0.0001,
      "514 002 web must be continuous and flat",
    );
    assert.ok(
      Math.abs(height(0.7, angle) - rim - 0.02) < 0.0001,
      "514 002 bearing seat moved",
    );
  }
}

// The reverse photograph is reflected relative to the train side.
function checkBridge(mesh) {
  const ray = new T.Raycaster();
  function depth(x, y) {
    ray.set(new T.Vector3(x, y, 0), new T.Vector3(0, 0, 1));
    return ray.intersectObject(mesh, false)[0]?.point.z;
  }
  for (const [x, y, z] of [
    [225, 111, 2.26],
    [252, 111, 2.31],
    [354, 263, 2.31],
    [354, 309, 2.26],
    [441, 178, 2.31],
    [441, 170.3, 2.345],
    [570, 334, 2.303],
    [570, 320, 2.26],
    [414, 371, 2.286],
    [414, 360, 2.26],
  ]) {
    const p = new T.Vector3(x - 441, y - 204, 0)
      .multiplyScalar(1 / 29.2)
      .applyAxisAngle(new T.Vector3(0, 0, 1), (86.7 * Math.PI) / 180);
    const actual = depth(p.x, p.y);
    assert.ok(
      Math.abs(actual - z) < 0.002,
      `Bridge reverse at ${x},${y}: ${actual}`,
    );
  }
  const screws = views.inspection.parts
    .find((p) => p.id === "train-bridge")
    .solid.items[0].tools.filter(
      (t) =>
        t.op === "cylinder" &&
        t.zMin === 0.95 &&
        (t.radius === 0.42 || t.radius === 0.63),
    );
  assert.equal(screws.length, 3);
  for (const { x, y, radius } of screws) {
    if (radius === 0.63) {
      assert.ok(
        depth(x + 0.617, y) === undefined &&
          Math.abs(depth(x + 0.675, y) - 2.29) < 0.002 &&
          Math.abs(depth(x + 0.74, y) - 2.26) < 0.002,
        "Missing bridge locator socket",
      );
      continue;
    }
    assert.ok(
      Math.abs(depth(x + 0.5, y) - 2.299) < 0.002 &&
        depth(x + 0.605, y) > 2.269 &&
        depth(x + 0.605, y) < 2.29 &&
        Math.abs(depth(x + 0.68, y) - 2.26) < 0.002,
      "Missing underside screw lead-in",
    );
  }
}

// Probe the finished plate in the 800 px Grundplatine reference frame.
function checkPlate(mesh) {
  const ray = new T.Raycaster();
  function height(x, y) {
    const p = new T.Vector3(x - 398, 405 - y, 0)
      .multiplyScalar(1.37 / 39)
      .applyAxisAngle(new T.Vector3(0, 0, 1), Math.PI / 6);
    p.z = 4;
    ray.set(p, new T.Vector3(0, 0, -1));
    return ray.intersectObject(mesh, false)[0]?.point.z;
  }
  // The stem is enclosed at the rim but exposed in the inner service window.
  const axis = views.inspection.parts
    .find((p) => p.id === "winding-stem")
    .datums.find((d) => d.name === "stem-axis");
  for (const x of [37, 48, 60, 67, 80, 110]) {
    const p = new T.Vector3(...axis.origin).addScaledVector(
      new T.Vector3(...axis.direction),
      ((398 - x) * 1.37) / 39,
    );
    ray.set(p, new T.Vector3(0, 0, 1));
    const bore = ray.intersectObject(mesh, false)[0]?.point.z;
    assert.ok(
      Math.abs(bore - axis.origin[2] - 0.421) < 0.002,
      `Stem bore at ${x}: ${bore}`,
    );
    for (const y of [395, 405, 415])
      assert.ok(height(x, y) - bore >= 0.15, `Stem roof at ${x},${y}`);
  }
  assert.equal(height(155, 405), undefined, "Blocked stem window");
  for (const degrees of [240, 262, 285]) {
    const angle = (degrees * Math.PI) / 180;
    for (const [r, z] of [
      [324, 2.26],
      [350, 1.25],
      [380, 1],
    ]) {
      const actual = height(
        398 + r * Math.cos(angle),
        405 - r * Math.sin(angle),
      );
      assert.ok(
        Math.abs(actual - z) < 0.001,
        `Plate step at ${degrees}°, radius ${r}: ${actual}`,
      );
    }
  }
  for (const [x, y, z] of [
    [470, 63, 2.248],
    [530, 91, 2.22],
    [595, 110, 2.22],
    [528, 102, 2.228],
    [584, 83, 1.54],
    [629, 130, 1.54],
    [629, 145, 1.365],
    [649, 151, 1.54],
    [672, 183, 2.04],
    [561, 173, 2.26],
    [620, 420, 0.71],
    [605, 408, 0.71],
    [585, 430, 0.71],
    [572, 428, 0.74],
    [550, 510, 0.74],
    [535, 554, 0.74],
    [518, 496, 0.588],
    [493, 434, 0.588],
    [620, 519, 1],
    [580, 551, 1],
    [679, 580, 1],
    [673, 607, 1],
  ]) {
    assert.ok(
      Math.abs(height(x, y) - z) < 0.001,
      `Train-side land at ${x},${y}`,
    );
  }
  // Check the inset and outside edges independently across the click ledge.
  for (let i = 55.5; i < 67; i++) {
    const a = (i * Math.PI) / 180;
    const at = (r) => height(398 + r * Math.cos(a), 405 - r * Math.sin(a));
    assert.ok(
      Math.abs(at(368.25) - 2.22) < 0.001 &&
        at(369.75) < 1.55 &&
        at(388.55) > 1.24 &&
        at(389.2) === undefined,
      `Click ledge out of register at ${i}°`,
    );
  }
  // The same tangent connects the two sweeps at the floor and at the lip.
  for (const [x, y] of [
    [413, 594],
    [469, 579],
    [550, 543],
  ]) {
    const edge = height(x, y);
    assert.ok(
      Math.abs(height(x, y - 2) - 0.74) < 0.001 &&
        edge > 0.95 &&
        edge < 1 &&
        Math.abs(height(x, y + 2) - 1) < 0.001,
      `Broken train pocket bevel at ${x},${y}`,
    );
  }
  assert.equal(height(528, 531), undefined, "Blind pilot beneath the fork");
  // Across each jewel the plate must hold the outer wall and leave a
  // flat annulus before the bevel, even where two wells meet.
  for (const [x, y, ruby, land, edge] of [
    [398, 405, 0.72, 1.1, 1.44],
    [338, 490, 0.41, 0.65, 0.84],
    [449, 492, 0.4, 0.58, 0.71],
    [522.6, 458.03, 0.42, 0.54, 0.67],
    [413, 572, 0.36, 0.416, 0.456],
  ]) {
    for (let i = 0; i < 16; i++) {
      const angle = (2 * Math.PI * i) / 16;
      const at = (r) =>
        height(
          x + ((r * 39) / 1.37) * Math.cos(angle),
          y + ((r * 39) / 1.37) * Math.sin(angle),
        );
      assert.ok(
        at(ruby - 0.012) === undefined &&
          at(ruby + 0.016) < 0.56 &&
          Math.abs(at(land) - 0.57) < 0.002 &&
          at(edge) > 0.58,
        `Missing ruby seat at ${x},${y} angle ${i}`,
      );
    }
  }

  // Sample inside the cone, twice on the flat, and beyond its rim.
  for (const [x, y, drill, rim, samples = 1] of [
    [277, 222, 7, 13],
    [435, 214, 8, 14],
    [239, 255, 6, 9],
    [244, 300, 8, 17],
    [531, 291, 9, 17, 16],
    [528, 531, 8, 15],
    [734, 349, 8, 13, 16],
    [261, 578, 9, 17],
    [140, 579, 10, 25],
    [65, 477, 9, 15],
    [108, 476, 11.25, 18.5],
    [285, 678, 11.25, 18.5],
    [604, 620, 11.25, 21.6],
    [305, 559, 9, 15.8],
  ]) {
    // Probe the entire annulus on the narrow engraved land.
    for (let i = 0; i < samples; i++) {
      const a = (2 * Math.PI * i) / samples;
      const probe = (r) => height(x + r * Math.cos(a), y + r * Math.sin(a));
      const cone = probe(drill + 0.6);
      const flat = probe(drill + 1.55);
      const edge = probe(rim - 1);
      const top = probe(rim + 0.35);
      assert.ok(
        cone < flat && Math.abs(flat - edge) < 0.002 && edge < top,
        `Plate bore at ${x},${y}, angle ${a}: ${[cone, flat, edge, top]}`,
      );
    }
  }
}

function checkClickSeat(plate, bridge) {
  const part = (id) => views.inspection.parts.find((p) => p.id === id);
  const click = part("click-assembly");
  const strip = click.solid.solid.base.items[0].solid.solid;
  assert.equal(strip.height, 0.125);
  const a = click.solid.rz;
  const along = new T.Vector3(Math.cos(a), Math.sin(a), 0);
  const across = new T.Vector3(-along.y, along.x, 0);
  const ray = new T.Raycaster();
  const anchor = new T.Vector3(click.pivotX, click.pivotY, 2.16);
  const gap = (x, normal) => {
    ray.set(anchor.clone().addScaledVector(along, x), normal);
    return ray.intersectObject(plate, false)[0]?.distance - strip.height / 2;
  };
  // Both edges are working surfaces. Probe the landing all the way to
  // the tangent station, not just at the end of the foot.
  for (let i = 1; i <= 38; i++)
    assert.ok(
      Math.abs(gap(-i * 0.05, across)) < 0.0002,
      "Interrupted click landing",
    );
  assert.ok(
    Math.abs(gap(0, across.clone().negate())) < 0.001,
    "Click misses its support post",
  );

  const { x, y } = part("train-screws").solid.items[0].base;
  for (let i = 0; i < 16; i++) {
    const theta = (i * Math.PI) / 8;
    const probe = (mesh, r, up) => {
      ray.set(
        new T.Vector3(
          x + r * Math.cos(theta),
          y + r * Math.sin(theta),
          up ? 0 : 4,
        ),
        new T.Vector3(0, 0, up ? 1 : -1),
      );
      return ray.intersectObject(mesh, false)[0]?.point.z;
    };
    const cone = probe(plate, 0.41, false);
    assert.ok(
      cone > 2.49 &&
        cone < 2.53 &&
        Math.abs(probe(plate, 0.47, false) - 2.55) < 0.001 &&
        Math.abs(probe(plate, 0.55, false) - 2.55) < 0.001 &&
        probe(plate, 0.59, false) < 2.54 &&
        probe(bridge, 0.617, true) === undefined &&
        Math.abs(probe(bridge, 0.66, false) - 2.62) < 0.001,
      "Locating boss must clear the bridge and leave an annular clamp seat",
    );
  }
}

function checkWheelSeats(scene) {
  const ray = new T.Raycaster();
  // Sample both sides of the joint. A flush hub and wheel should never
  // return two front faces at the same depth.
  for (const [id, radius, top] of [
    ["fourth-wheel", 0.28, 2.21],
    ["escape-wheel", 0.165, 2.18],
  ]) {
    const entries = scene.entries.filter((e) => e.id === id);
    const pivot = entries.find((e) => e.role === "pivot");
    const surfaces = entries.map((e) => e.mesh);
    for (let i = 0; i < 32; i++) {
      const angle = (2 * Math.PI * (i + 0.37)) / 32;
      for (const offset of [-0.012, 0.012]) {
        const r = radius + offset;
        const origin = pivot.origin
          .clone()
          .add(new T.Vector3(r * Math.cos(angle), r * Math.sin(angle), 3));
        ray.set(origin, new T.Vector3(0, 0, -1));
        const hits = ray
          .intersectObjects(surfaces, false)
          .filter((h) => Math.abs(h.point.z - top) < 0.0001);
        assert.equal(
          hits.length,
          1,
          `${id}: gap or overlapping faces at radius ${r}`,
        );
        assert.equal(
          hits[0].object === pivot.mesh,
          offset < 0,
          `${id}: wrong hub diameter`,
        );
      }
    }
  }
}

function checkFork(scene) {
  const fork = views.inspection.parts.find((p) => p.id === "pallet-fork");
  const local = fork.solid.items.find((s) => s.op === "transform");
  const steel = bundle.meshes[fork.id].submeshes.find(
    (s) => !s.role && s.color === fork.color,
  );
  const body = scene.entries.find(
    (e) => e.mesh.geometry.index.array === steel.indices,
  ).mesh;
  const ray = new T.Raycaster();
  const face = (x, y, below = false) => {
    const p = new T.Vector3(x, y, below ? 0 : 2).applyAxisAngle(
      new T.Vector3(0, 0, 1),
      local.rz,
    );
    p.x += local.x;
    p.y += local.y;
    ray.set(p, new T.Vector3(0, 0, below ? 1 : -1));
    return ray.intersectObject(body, false)[0]?.point.z;
  };
  // The shank is hollowed on one side only. The two eyes at the
  // dart are through-punches in the steel, not shallow recesses.
  for (const x of [-0.7, -1.1, -1.68]) {
    assert.ok(Math.abs(face(x, 0) - 1.136) < 0.001, "Missing fork channel");
    assert.ok(
      Math.abs(face(x, 0, true) - 1.04) < 0.001,
      "Fork back cut through",
    );
    assert.ok(Math.abs(face(x, 0.115) - 1.22) < 0.001, "Fork rail cut away");
  }
  for (const y of [-0.235, 0.235]) {
    assert.equal(face(-2.2, y), undefined, "Blocked rivet eye");
    assert.ok(
      Math.abs(face(-2.2, 1.35 * y) - 1.22) < 0.001,
      "Missing horn shoulder",
    );
  }
}

function checkPalletMount(scene) {
  const find = (id, role) =>
    scene.entries.find((e) => e.id === id && (!role || e.role === role)).mesh;
  const plate = find("main-plate", "pallet-tube"),
    cock = find("pallet-cock"),
    screws = find("pallet-screws");
  const ray = new T.Raycaster();
  function probe(mesh, x, y, z, below = false) {
    const p = new T.Vector3(x - 398, 405 - y, 0)
      .multiplyScalar(1.37 / 39)
      .applyAxisAngle(new T.Vector3(0, 0, 1), Math.PI / 6);
    p.z = below ? 0 : 4;
    ray.set(p, new T.Vector3(0, 0, below ? 1 : -1));
    const actual = ray.intersectObject(mesh, false)[0]?.point.z;
    assert.ok(
      Math.abs(actual - z) < 0.001,
      `Pallet mount at ${x},${y}: expected ${z}, got ${actual}`,
    );
  }
  // Both annular contacts must survive the stepped cuts on the loose bridge.
  for (const [x, y, step] of [
    [598, 504, 1.66],
    [659, 357, 1.636],
  ]) {
    const at = (r) => x - (r * 39) / 1.37;
    probe(plate, at(0.655), y, 1.36);
    probe(cock, at(0.655), y, 1.36, true);
    probe(cock, at(0.655), y, 1.6);
    probe(screws, at(0.655), y, 1.6, true);
    probe(cock, at(0.78), y, 1.6);
    probe(cock, at(0.9), y, step);
    probe(cock, at(1.03), y, 1.66);
  }
  probe(cock, 565, 471, 1.39, true);
  probe(cock, 573, 471, 1.36, true);
}

function checkDialPlate(mesh, jumper) {
  const ray = new T.Raycaster();
  function depth(x, y) {
    ray.set(new T.Vector3(x, y, -2), new T.Vector3(0, 0, 1));
    return ray.intersectObject(mesh, false)[0]?.point.z;
  }
  // Sample the date track, both rim steps and the floor of the driver recess.
  for (const [x, y, z] of [
    [395, 25, 0.084],
    [395, 43, 0.21],
    [395, 64, 0.32],
    [395, 157, 0.33],
    [395, 182, 0.21],
    [271, 208, 0.49],
    [312, 553, 0.35],
    [393, 628, 0.196],
  ]) {
    const p = new T.Vector3(395 - x, 398 - y, 0)
      .multiplyScalar(13.7 / 385)
      .applyAxisAngle(new T.Vector3(0, 0, 1), Math.PI / 6);
    const actual = depth(p.x, p.y);
    assert.ok(
      Math.abs(actual - z) < 0.001,
      `Dial-side ledge at ${x},${y}: ${actual}`,
    );
  }
  // Look up from inside the pocket so the top of the lip cannot mask a gap.
  const probe = new T.Vector3(395 - 312, 398 - 550.7, 0)
    .multiplyScalar(13.7 / 385)
    .applyAxisAngle(new T.Vector3(0, 0, 1), Math.PI / 6);
  ray.set(probe, new T.Vector3(0, 0, 1));
  const tip = ray.intersectObject(jumper, false)[0]?.point.z;
  probe.z = 0.3;
  ray.set(probe, new T.Vector3(0, 0, -1));
  const underside = ray.intersectObject(mesh, false)[0]?.point.z;
  assert.ok(
    Math.abs(tip - underside) < 0.0001 && depth(probe.x, probe.y) < tip - 0.02,
    "Date jumper tip must bear under the plate lip",
  );
  const plate = views.inspection.parts.find((p) => p.id === "main-plate");
  const seats = plate.solid.items[0].tools.filter(
    (t) =>
      t.op === "revolve" &&
      t.profile.length === 8 &&
      t.profile[0][0] === 0 &&
      t.profile[0][1] < 0.55,
  );
  assert.equal(seats.length, 19, "Dial-side seat count");
  for (const [i, a] of seats.entries()) {
    for (const b of seats.slice(i + 1)) {
      const web =
        Math.hypot(a.x - b.x, a.y - b.y) - a.profile[1][0] - b.profile[1][0];
      assert.ok(
        web >= 0.02,
        `Dial-side counterbores leave only ${web} mm of metal`,
      );
    }
  }
  for (const { x, y, profile } of seats) {
    const [, , [rim, face], , [, floor], , [pilot]] = profile;
    // Adjacent wells can interrupt a rim, but must not machine the seat away.
    const intact = [0, Math.PI / 2, Math.PI, -Math.PI / 2].some((angle) => {
      const probe = (r) =>
        depth(x + r * Math.cos(angle), y + r * Math.sin(angle));
      const taper = probe(pilot + 0.03);
      const flat = probe((pilot + rim) / 2);
      return (
        taper > flat + 0.015 &&
        Math.abs(flat - floor) < 0.002 &&
        Math.abs(probe(rim + 0.015) - face) < 0.002
      );
    });
    assert.ok(intact, `Missing counterbore or taper at ${x},${y}`);
  }
}

function check(world, expected) {
  const scene = new CadMeshes(world, bundle, new Map());
  const seen = new Set();
  const byStep = new Map();
  for (const layer of world.layers) {
    const steps = layer.children.filter((n) => n.cadStep != null);
    if (world.bench) assert.equal(steps[0]?.cadStep, layer.id);
    else if (layer.key !== "1") {
      assert.equal(steps.length, 1, `Step ${layer.key} must request CAD`);
      assert.equal(steps[0].cadStep, Number(layer.key));
    }
    if (!["1", "2", "5", "12"].includes(layer.key))
      assert.equal(
        layer.children.length,
        steps.length,
        "Unexpected parallel geometry on " + (layer.key ?? layer.id),
      );
    for (const spec of steps)
      scene.build(spec.cadStep, () => new T.MeshBasicMaterial());
  }
  assert.equal(scene.pieces.size, 0, "Not all CAD groups were mounted");
  for (const entry of scene.entries) {
    const { mesh, id, origin } = entry;
    const part = bundle.meshes[id];
    assert.deepEqual([origin.x, origin.y], [part.pivotX, part.pivotY], id);
    const ref = (part.submeshes ?? [part]).find(
      (s) => s.indices === mesh.geometry.index.array,
    );
    assert.ok(ref && !seen.has(ref), "Missing or duplicated geometry: " + id);
    assert.ok(
      bytes(ref.positions).equals(
        bytes(mesh.geometry.attributes.position.array),
      ),
      `Coordinate drift: ${id}`,
    );
    if (world === views.watch) checkSpring(entry, ref.positions);
    if (id === "second-reduction") checkReductionWheel(entry);
    byStep.set(ref.step, mesh);
    seen.add(ref);
  }
  if (world === views.watch) {
    console.log(
      `${checkFasteners(views.inspection, byStep)} screw bodies, dimensions and baked slots verified.`,
    );
    const plate = scene.entries
      .filter((e) => e.id === "main-plate")
      .sort(
        (a, b) => b.mesh.geometry.index.count - a.mesh.geometry.index.count,
      )[0];
    const bridge = scene.entries
      .filter((e) => e.id === "train-bridge")
      .sort(
        (a, b) => b.mesh.geometry.index.count - a.mesh.geometry.index.count,
      )[0];
    checkBridge(bridge.mesh);
    checkPlate(plate.mesh);
    checkClickSeat(plate.mesh, bridge.mesh);
    checkPalletMount(scene);
    checkWheelSeats(scene);
    checkFork(scene);
    checkDialPlate(plate.mesh, byStep.get(13));

    // Verify the mounted parts, not just the angles supplied by Elm.
    for (const i of [0, 193, 433, 720]) {
      const cad = views.winding[i];
      scene.pose({ cad, springPack: views.packs[2] });
      for (const id of [
        "second-reduction",
        "ratchet-wheel",
        "ratchet-screw",
        "arbor",
      ]) {
        const entry = scene.entries.find((e) => (e.role ?? e.id) === id);
        assert.ok(
          Math.abs(entry.pivot.rotation.z - cad.motions[id].radians) < 1e-6,
          id + " out of phase",
        );
      }
    }
  }
  for (const ref of expected)
    assert.ok(seen.has(ref), `Unmapped service step ${ref.step}`);
  return seen.size;
}
const watch = check(views.watch, pieces);
const bench = check(
  views.bench,
  pieces.filter(
    (s) =>
      [31, 34, 46].includes(s.step) ||
      ["banking", "curb-pins"].includes(s.role),
  ),
);
const barrel = check(
  { ...views.watch, barrelOnly: true, layers: views.barrel },
  pieces.filter((s) => s.step === 44),
);
console.log(
  `CAD parity: ${watch} watch, ${bench} escapement and ${barrel} barrel mesh groups match Inspection.`,
);
