import assert from "node:assert/strict";
import initOC from "replicad-opencascadejs";
import { contact } from "./profile.mjs";
import { ratchetCycle } from "./ratchet.mjs";
import { bladePoint } from "./service.mjs";
import { windingLift } from "../src/cad-meshes.js";
import { buildSolid, measureVolume, rotateShapeAroundZ } from "./kernel.mjs";

function checkBalanceCock(assembly) {
  const part = (id) => assembly.parts.find((p) => p.id === id);
  const plate = part("main-plate");
  const seat = plate.datums.find((d) => d.name === "bridge-seat").z;
  const cock = part("balance-cock");
  const body = cock.solid.items[0];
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
    click = part("click-assembly");
  const rim = ratchet.solid.solid.base;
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
  assert.equal(crests, 52);
  assert.ok(
    radii.filter((r) => outer - r < 0.04).length >= 5 * crests,
    "Narrow ratchet crowns",
  );
  // Manual winding: CCW (i < 360) freewheels at 0, CW (i >= 360) advances ratchet at 34:52.
  for (const [idx, { motions }] of winding.entries()) {
    const deg = idx - 360;
    const expected = deg > 0 ? ((deg * Math.PI) / 180) * (34 / 52) : 0;
    const expectedCrown = deg > 0 ? -((deg * Math.PI) / 180) : 0;
    assert.ok(
      Math.abs(motions["ratchet-wheel"].radians - expected) < 1e-7,
      `Manual wind ratio drift at ${deg}°`,
    );
    assert.ok(
      Math.abs(motions["crown-wheel"].radians - expectedCrown) < 1e-7,
      `Crown wheel ratio drift at ${deg}°`,
    );
    assert.equal(motions["arbor"].radians, motions["ratchet-wheel"].radians);
    assert.equal(
      motions["ratchet-screw"].radians,
      motions["ratchet-wheel"].radians,
    );
  }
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
    "Ratchet: 721 manual-wind samples (34:52) and 513 click positions.",
  );
}

// The assembly treats each of these groups as one part. Check the
// internal interfaces separately, including positive stops in both directions.
export async function checkWinding({ inspection, winding }) {
  checkBalanceCock(inspection);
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
}
