import assert from "node:assert/strict";
import initOC from "replicad-opencascadejs";
import { contact, nearest } from "./profile.mjs";
import { ratchetCycle } from "./ratchet.mjs";
import { bladePoint } from "./service.mjs";
import { windingLift } from "../src/cad-meshes.js";
import { buildSolid, measureVolume, rotateShapeAroundZ } from "./kernel.mjs";

// Service manual p. 5: register the actual holes and weight profile,
// independently of the angle chosen by the viewport action.
function checkTiming(assembly, fitting) {
  const part = (id) => assembly.parts.find((p) => p.id === id);
  const { motions } = fitting;
  const rotate = ([x, y], angle) => [
    x * Math.cos(angle) - y * Math.sin(angle),
    x * Math.sin(angle) + y * Math.cos(angle),
  ];
  const center = (outline) =>
    outline.reduce(
      ([x, y], [u, v]) => [x + u / outline.length, y + v / outline.length],
      [0, 0],
    );
  function aligned([x, y], [u, v], label) {
    assert.ok(x * u + y * v > 0 && Math.abs(x * v - y * u) < 1e-6, label);
  }
  const first = part("first-reduction");
  const plate = part("main-plate");
  const seat = plate.datums.find((d) => d.name === "bridge-seat").z;
  const cock = part("balance-cock");
  const body = cock.solid.items[0];
  const face = body.base.items[0].outline;
  const shoulder = face.some(([x, y], i) => {
    const [u, v] = face[(i + 1) % face.length];
    const length = Math.hypot(u - x, v - y);
    if (length < 6) return false;
    const normal = (p) =>
      ((p.pivotX - x) * (v - y) - (p.pivotY - y) * (u - x)) / length;
    return (
      normal(cock) * normal(first) < 0 &&
      Math.abs(Math.abs(normal(first)) - 3.225) < 0.01 &&
      Math.abs(Math.abs(normal(cock)) - 1.651) < 0.01
    );
  });
  assert.ok(
    shoulder,
    "Missing straight tangent between cock and reduction wheel",
  );
  const strokes = body.tools.filter(
    (t) => t.op === "transform" && t.solid.op === "prism",
  );
  assert.equal(strokes.length, 6);
  const staff = part("balance-complete");
  const ticks = [];
  let radial = 0;
  for (const { x, y, rz, solid } of strokes) {
    const width = 2 * Math.max(...solid.outline.map(([, y]) => y));
    assert.ok(
      Math.abs(width - 0.116) < 1e-6 && solid.zMin === 3.909,
      "Inconsistent scale cutter",
    );
    const bearing = Math.atan2(y - staff.pivotY, x - staff.pivotX);
    const delta = rz - bearing;
    if (Math.hypot(y - staff.pivotY, x - staff.pivotX) < 4) {
      assert.ok(Math.abs(Math.sin(delta)) < 1e-6, "Tick misses balance staff");
      const halfLength = Math.max(...solid.outline.map(([x]) => x));
      const startRadius =
        Math.hypot(y - staff.pivotY, x - staff.pivotX) - halfLength;
      assert.ok(
        Math.abs(startRadius - 2.88) < 1e-6,
        "Tick misses common inner circle",
      );
      ticks.push(bearing);
    }
    if (Math.abs(Math.sin(delta)) < 1e-6) radial++;
    else
      assert.ok(
        Math.abs(Math.cos(delta)) < 1e-6,
        "Sign is not tangent to the scale",
      );
  }
  assert.equal(radial, 4, "Three radial ticks and the upright of the plus");
  assert.equal(ticks.length, 3);
  ticks.sort((a, b) => a - b);
  for (const gap of [ticks[1] - ticks[0], ticks[2] - ticks[1]])
    assert.ok(
      Math.abs(gap - Math.PI / 10) < 1e-6,
      "Balance ticks must be 18° apart",
    );
  assert.equal(
    cock.datums.find((d) => d.name === "foot-seating-plane").z,
    seat,
  );
  const pilot = plate.solid.items.find(
    (s) =>
      s.op === "revolve" &&
      s.z < seat &&
      s.profile.some(([, z]) => s.z + z > seat),
  );
  assert.ok(pilot, "Missing balance-cock locator on bridge seat");
  const bore = cock.solid.items[0].tools.find(
    (t) => t.x === pilot.x && t.y === pilot.y,
  );
  assert.ok(
    bore?.radius > Math.max(...pilot.profile.map(([r]) => r)) &&
      bore.zMin <= seat,
    "Missing balance-cock locating hole",
  );
  const hole = first.solid.solid.items[0].solid.holes[1];
  aligned(
    rotate(center(hole), first.solid.rz + motions[first.id].radians),
    [pilot.x - first.pivotX, pilot.y - first.pivotY],
    "Reduction timing hole misses cock locator",
  );
  const weight = part("oscillating-weight").solid.items.find(
    (i) => i.role === "weight",
  ).solid.solid;
  // The two radial ends of the turning tool bound the retained sector.
  const [origin, left, ...rim] = weight.tools[0].outline;
  const right = rim.at(-1);
  assert.equal(Math.hypot(...origin), 0);
  const bisector = center([left, right]);
  assert.ok(
    Math.abs(
      2 * Math.acos(Math.hypot(...bisector) / Math.hypot(...left)) -
        (115 * Math.PI) / 180,
    ) < 1e-6,
    "Wrong mass sector angle",
  );
  aligned(
    rotate(bisector, motions["oscillating-weight"].radians),
    part("winding-stem").datums[0].direction,
    "Rotor midpoint misses stem",
  );
}

function checkBalanceSweep(oc, parts, inspection) {
  const wheel = parts.get("fourth-wheel").items[0].base.solid;
  const balance = parts
    .get("balance-complete")
    .items.find((s) => s.op === "transform");
  const [rim, hub, arms] = balance.solid.items.find((m) => m.role === "rim")
    .solid.items;
  const radius = (p) =>
    Math.max(...p.outline.map(([x, y]) => Math.hypot(x, y)));
  const top = (s) => s.z + Math.max(...s.profile.map(([, z]) => z));
  const rimRadius = Math.max(...rim.profile.map(([r]) => r));
  const reach = Math.hypot(balance.x, balance.y) - radius(wheel);
  assert.ok(
    reach < rimRadius && reach > Math.max(...hub.profile.map(([r]) => r)),
    "Fourth wheel must cross the balance rim in plan",
  );
  assert.ok(
    wheel.zMin - top(rim) >= 0.05,
    "Fourth wheel must pass above the balance rim",
  );

  // The rim and hub are axisymmetric. Fill the spokes’ entire swept
  // volume so a screw between the arms cannot escape a static fit test.
  const low = Math.min(...arms.items.map((a) => a.zMin));
  const high = Math.max(...arms.items.map((a) => a.zMin + a.height));
  assert.ok(
    wheel.zMin - high >= 0.05,
    "Fourth wheel fouls the swinging spokes",
  );
  const sweep = buildSolid(oc, {
    op: "cylinder",
    x: balance.x,
    y: balance.y,
    radius: Math.max(...arms.items.map(radius)),
    bore: 0,
    zMin: low,
    height: high - low,
  });
  const plate = buildSolid(oc, parts.get("main-plate"));
  for (const id of ["pallet-screws", "pallet-cock", "main-plate"]) {
    const gap = new oc.BRepExtrema_DistShapeShape(
      sweep,
      id === "main-plate" ? plate : buildSolid(oc, parts.get(id)),
    );
    assert.ok(gap.IsDone() && gap.Value() >= 0.05, "Spoke sweep fouls " + id);
    gap.delete();
  }
  const fork = inspection.parts.find((p) => p.id === "pallet-fork");
  const lever = buildSolid(oc, fork.solid);
  for (const pose of inspection.dynamicPoses) {
    const moved = rotateShapeAroundZ(
      oc,
      lever,
      fork.pivotX,
      fork.pivotY,
      pose.forkRad,
    );
    const gap = new oc.BRepExtrema_DistShapeShape(plate, moved);
    assert.ok(
      gap.IsDone() && gap.Value() >= 0.003,
      `Pallet fork fouls plate at ${pose.forkRad} rad`,
    );
    gap.delete();
  }
  const pinion = parts
    .get("escape-wheel")
    .items.find(
      (s) => s.base?.solid.op === "prism" && !s.base.solid.holes.length,
    ).base.solid;
  const overlap =
    Math.min(pinion.zMin + pinion.height, wheel.zMin + wheel.height) -
    Math.max(pinion.zMin, wheel.zMin);
  assert.ok(
    overlap >= 0.09,
    "Insufficient fourth-wheel engagement with the escape pinion",
  );
}

function checkRatchet(assembly, winding) {
  const part = (id) => assembly.parts.find((p) => p.id === id);
  const ratchet = part("ratchet-wheel"),
    reduction = part("second-reduction"),
    click = part("click-assembly");
  const rim = ratchet.solid.solid.base;
  const pinion = reduction.solid.solid.base.items[0];
  const blade = click.solid.solid.base.items[1].outline;
  const length = Math.min(...blade.map(([x]) => x));
  const cycle = ratchetCycle(click, ratchet);
  const rotate = ([x, y], angle) => [
    x * Math.cos(angle) - y * Math.sin(angle),
    x * Math.sin(angle) + y * Math.cos(angle),
  ];
  const place = (p, xy, angle = 0) => {
    const [x, y] = rotate(xy, p.solid.rz + angle);
    return [p.solid.x + x, p.solid.y + y];
  };
  const radii = rim.outline.map(([x, y]) => Math.hypot(x, y));
  const outer = Math.max(...radii);
  const crests = radii.filter((r) => outer - r < 1e-6).length;
  assert.equal(crests, 62);
  assert.ok(
    radii.filter((r) => outer - r < 0.04).length >= 5 * crests,
    "Narrow ratchet crowns",
  );
  assert.ok(
    Math.min(rim.zMin + rim.height, pinion.zMin + pinion.height) -
      Math.max(rim.zMin, pinion.zMin) >
      0.2,
  );
  for (const { motions } of winding) {
    assert.ok(
      Math.abs(
        62 * motions["ratchet-wheel"].radians +
          15 * motions["second-reduction"].radians,
      ) < 1e-8,
      "Ratchet ratio drift",
    );
  }
  let low = Infinity,
    high = 0;
  for (let i = 0; i <= 360; i++) {
    const angle = (-cycle.pitch * i) / 360;
    const teeth = rim.outline.map((v) => place(ratchet, v, angle));
    const leaves = pinion.outline.map((v) =>
      place(reduction, v, (-angle * 62) / 15),
    );
    assert.equal(
      contact(teeth, leaves),
      "clear",
      "Pinion collides with ratchet at sample " + i,
    );
    const gap = nearest(teeth, leaves);
    low = Math.min(low, gap);
    high = Math.max(high, gap);
  }
  assert.ok(low > 0.001 && high < 0.005, `Ratchet gap ${low}–${high} mm`);
  for (let i = 0; i <= 512; i++) {
    const angle = (-cycle.pitch * i) / 256;
    const lift = windingLift(cycle, angle);
    const teeth = rim.outline.map((v) => place(ratchet, v, angle));
    const leaf = blade.map(([x, y]) =>
      place(click, bladePoint(x, y, length, -lift)),
    );
    assert.notEqual(
      contact(teeth, leaf),
      "blocked",
      "Click enters ratchet at sample " + i,
    );
  }
  console.log(
    `Ratchet: 361 pinion positions, ${(low * 1000).toFixed(2)}–${(high * 1000).toFixed(2)} µm gap; 513 click positions.`,
  );
}

// The assembly treats each of these groups as one part. Check the
// internal interfaces separately, including positive stops in both directions.
export async function checkWinding({ inspection, winding, fitting }) {
  checkTiming(inspection, fitting);
  checkRatchet(inspection, winding);
  const oc = await initOC();
  const parts = new Map(inspection.parts.map((p) => [p.id, p.solid]));
  checkBalanceSweep(oc, parts, inspection);
  const common = (a, b) => {
    const cut = new oc.BRepAlgoAPI_Common(a, b);
    const volume = measureVolume(oc, cut.Shape());
    cut.delete();
    return volume;
  };
  // A single assembled-part check cannot detect a floating ruby or a
  // branch passing through its stone. Test each joint in the fork frame.
  const [staff, local] = parts.get("pallet-fork").items;
  const [blank, guard, ...stones] = local.solid.items;
  assert.equal(stones.length, 2);
  const steel = buildSolid(oc, blank);
  const pivot = buildSolid(oc, { ...staff.solid, x: 0, y: 0 });
  for (const [name, piece] of [
    ["staff", pivot],
    ["guard rivet", buildSolid(oc, guard)],
    ["entry stone", buildSolid(oc, stones[0])],
    ["exit stone", buildSolid(oc, stones[1])],
  ]) {
    const gap = new oc.BRepExtrema_DistShapeShape(steel, piece);
    assert.ok(
      gap.IsDone() && gap.Value() < 1e-6 && common(steel, piece) < 1e-8,
      `Pallet fork: incorrect fit on ${name}`,
    );
    gap.delete();
  }

  const barrel = parts.get("barrel-complete").solid.items;
  const member = (items, role) =>
    buildSolid(
      oc,
      items.find((s) => s.role === role),
    );
  const arbor = member(barrel, "arbor");
  const ribbon = member(barrel, "mainspring");
  assert.ok(
    common(arbor, ribbon) < 1e-8,
    "Arbor penetrates the spring eye at rest",
  );
  for (const angle of [-0.04, 0.04]) {
    assert.ok(
      common(rotateShapeAroundZ(oc, arbor, 0, 0, angle), ribbon) > 1e-5,
      "Arbor hook can turn through the held eye",
    );
  }

  // Isolate the shoulder so that the hook cannot mask a missing stop.
  const hub = buildSolid(
    oc,
    barrel.find((item) => item.role === "arbor").solid.base.items[0],
  );
  assert.ok(
    common(rotateShapeAroundZ(oc, hub, 0, 0, 0.024), ribbon) > 1e-4,
    "Inner tail does not catch the arbor step",
  );

  const rotor = parts.get("oscillating-weight").items;
  // Before trimming to the sector, the turned blank is the swept volume.
  const back = rotor.find(
    (item) => item.role === "weight" && item.solid.solid.op === "cut",
  );
  const sweep = buildSolid(oc, back.solid.solid.base);
  for (const [id, minimum] of [
    ["balance-cock", 0.08],
    ["balance-screw", 0.04],
    ["balance-complete", 0.08],
    ["stud-screw", 0.04],
  ]) {
    const distance = new oc.BRepExtrema_DistShapeShape(
      sweep,
      buildSolid(oc, parts.get(id)),
    );
    assert.ok(
      distance.IsDone() && distance.Value() >= minimum,
      "Rotor underweight fouls " + id,
    );
    distance.delete();
  }
  const balls = rotor.filter((m) => m.role === "bearing-balls");
  assert.equal(balls.length, 5);
  const inner = member(rotor, "bearing-core");
  const cage = member(rotor, "bearing-cage");
  const head = member(rotor, "bearing-head");
  const outer = buildSolid(
    oc,
    rotor.find(
      (s) =>
        s.op === "paint" &&
        s.solid.op === "revolve" &&
        s.solid.x === 0 &&
        s.solid.y === 0,
    ),
  );
  const shift = (shape, z) => {
    const t = new oc.gp_Trsf();
    t.SetTranslation(new oc.gp_Vec(0, 0, z));
    return new oc.BRepBuilderAPI_Transform(shape, t, false).Shape();
  };
  // Insert 511 002 through the bridge before fitting 836 002 from below.
  const first = parts.get("first-reduction");
  // Extrude the swept tooth circle past the cock. A static pair check alone
  // would also pass with the cock overhanging the wheel.
  const teeth = first.solid.items[0].solid;
  const envelope = buildSolid(oc, {
    op: "cylinder",
    x: first.x,
    y: first.y,
    radius: Math.max(...teeth.outline.map((p) => Math.hypot(...p))),
    zMin: teeth.zMin,
    height: 2,
    bore: 0,
  });
  const clearance = new oc.BRepExtrema_DistShapeShape(
    envelope,
    buildSolid(oc, parts.get("balance-cock")),
  );
  assert.ok(
    clearance.IsDone() && clearance.Value() >= 0.1,
    "Balance cock obscures first reduction teeth",
  );
  clearance.delete();
  const journal = first.solid.items.find((s) => s.role === "pivot");
  const jewel = parts
    .get("train-bridge")
    .items.find(
      (s) => s.op === "paint" && s.solid.x === first.x && s.solid.y === first.y,
    ).solid;
  const bore = Math.min(...jewel.profile.map(([r]) => r));
  const top = Math.max(...jewel.profile.map(([, z]) => z));
  const profile = journal.solid.profile;
  const radiusAt = (z) => {
    const i = profile.findIndex(([, h]) => h > z);
    const [a, lo] = profile[i - 1],
      [b, hi] = profile[i];
    return a + ((b - a) * (z - lo)) / (hi - lo);
  };
  const passing = profile.filter(([, z]) => z <= top);
  const gap = bore - Math.max(radiusAt(top), ...passing.map(([r]) => r));
  assert.ok(
    gap > 0.004 && gap < 0.025,
    "First reduction cannot pass the bridge jewel",
  );

  const holder = parts.get("first-reduction-holder");
  const clip = buildSolid(oc, holder);
  const shaft = buildSolid(oc, { ...first, solid: journal });
  const ruby = buildSolid(oc, jewel);
  assert.ok(common(shaft, clip) < 1e-8, "Clip binds in arbor groove");
  for (const dz of [-0.055, 0.055])
    assert.ok(
      common(shift(shaft, dz), clip) > 1e-5,
      "Clip can slip past the arbor shoulder",
    );
  assert.ok(
    common(shift(clip, 0.08), ruby) > 1e-5,
    "Retainer can pass the upper jewel",
  );
  const slotRadius = Math.min(
    ...holder.solid.outline.map((p) => Math.hypot(...p)),
  );
  const throat = Math.min(
    ...holder.solid.outline.filter(([x]) => x < 0).map(([, y]) => Math.abs(y)),
  );
  const mid = holder.solid.zMin + holder.solid.height / 2;
  const neck = radiusAt(mid);
  const relief = Math.min(
    ...holder.solid.outline
      .filter(([x, y]) => x > Math.abs(y))
      .map(([x, y]) => Math.hypot(x, y)),
  );
  assert.ok(
    relief > 0.5 && relief < 0.8,
    "Missing C-clip relief opposite the mouth",
  );
  assert.ok(
    throat < neck && neck - throat < 0.015 && neck < slotRadius,
    "C-clip must close behind the groove neck",
  );
  const feet = parts.get("dial-feet").items;
  const pins = parts.get("eccentric-dial-pins").items;
  assert.equal(feet.length, 2);
  assert.equal(pins.length, 2);
  for (const [i, pin] of pins.entries()) {
    const foot = buildSolid(oc, feet[i]);
    const cam = buildSolid(oc, pin);
    const { x, y } = pin.solid;
    for (const degrees of [0, 45, 90, 135, 180]) {
      const turned = rotateShapeAroundZ(
        oc,
        cam,
        x,
        y,
        (degrees * Math.PI) / 180,
      );
      const distance = new oc.BRepExtrema_DistShapeShape(foot, turned);
      assert.ok(distance.IsDone());
      if (degrees === 0)
        assert.ok(
          distance.Value() < 1e-6 && common(foot, turned) < 1e-8,
          "Dial cam is not tangent at lock",
        );
      else
        assert.ok(
          distance.Value() > 0.02,
          "Dial foot still obstructed after release",
        );
      distance.delete();
    }
  }
  for (const spec of balls) {
    const ball = buildSolid(oc, spec);
    for (const seat of [inner, cage, head, outer])
      assert.ok(common(ball, seat) < 1e-8, "Bearing interference at rest");
    assert.ok(
      common(shift(ball, -0.06), cage) > 1e-5,
      "Ball can fall through cage",
    );
    const lifted = shift(ball, 0.23);
    assert.ok(
      common(lifted, head) + common(lifted, outer) > 1e-5,
      "Ball can escape through race",
    );
  }
  const b = balls[0].solid.solid;
  const track = Math.hypot(b.x, b.y);
  const radius = Math.max(...b.profile.map(([r]) => r));
  for (const { motions } of winding) {
    const travel = motions["oscillating-weight"].radians;
    const roll = motions["bearing-balls"].radians;
    assert.equal(motions["bearing-cage"].radians, roll);
    assert.ok(
      Math.abs(2 * track * roll - (track + radius) * travel) < 1e-7,
      "Ball orbit drift",
    );
  }
}
