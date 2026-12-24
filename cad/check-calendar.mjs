import assert from "node:assert/strict";
import {
  bendReturn,
  dateJumperPoint,
  returnRig,
  yokePoint,
} from "./returns.mjs";

import { contact, closest, nearest } from "./profile.mjs";

const tau = 2 * Math.PI;
const rotate = ([x, y], angle) => [
  x * Math.cos(angle) - y * Math.sin(angle),
  x * Math.sin(angle) + y * Math.cos(angle),
];

// Machined recesses do not change the working outline.
const plain = (solid) => (solid.op === "cut" ? plain(solid.base) : solid);

function checkJumper(part, samples, calendar) {
  const arm = part("date-jumper"),
    seat = arm.solid.items.find((s) => s.op === "revolve");
  const guard = part("date-dial-guard").solid.base;
  const plate = part("main-plate").solid.items;
  const post = plate.find(
    (s) => s.op === "revolve" && s.x === arm.pivotX && s.y === arm.pivotY,
  );
  assert.ok(post, "Missing date jumper post");
  const leaf = arm.solid.items[0];
  assert.equal(leaf.holes.length, 2);
  const bore = Math.min(...seat.profile.map(([r]) => r));
  assert.ok(
    bore > 0.2 &&
      leaf.holes[1].every(
        ([x, y]) => Math.abs(Math.hypot(x - seat.x, y - seat.y) - bore) < 1e-6,
      ),
    "Tab must have a through-hole",
  );
  const journal =
    closest([post.x, post.y], leaf.holes[0]) -
    Math.max(
      ...post.profile
        .filter(([, z]) => post.z + z <= leaf.zMin + leaf.height)
        .map(([r]) => r),
    );
  assert.ok(
    journal > 0.01 && journal < 0.03 && leaf.zMin > guard.zMin + guard.height,
    "Jumper not captive under guard",
  );
  const rim = part("date-dial").solid.items.find((s) => s.op === "prism");
  const radius = Math.max(...seat.profile.map(([r]) => r));
  const land = seat.profile
    .filter(([r]) => r === radius)
    .map(([, z]) => z + seat.z);
  assert.ok(
    Math.min(...land) < rim.zMin + rim.height && Math.max(...land) > rim.zMin,
    "Jumper misses the tooth plane",
  );
  function seated(angle, lift) {
    const [x, y] = rotate([seat.x - arm.pivotX, seat.y - arm.pivotY], lift);
    const roller = [x + arm.pivotX, y + arm.pivotY];
    const center = rotate(roller, -angle);
    assert.ok(
      closest(roller, guard.outline) - radius > 0.02,
      "Jumper strikes edge of guard",
    );
    assert.ok(
      Math.abs(closest(center, rim.holes[0]) - radius) < 1e-6,
      "Jumper penetrated or lost the date ring",
    );
  }
  assert.equal(samples.length, 721);
  assert.ok(
    samples[0] === 0 && samples.at(-1) === 0 && Math.max(...samples) > 0.1,
  );
  const pocket = plate[0].tools.find(
    (t) => t.op === "prism" && t.zMin === leaf.zMin,
  );
  assert.ok(
    pocket.zMin + pocket.height > leaf.zMin + leaf.height,
    "Shallow jumper pocket",
  );
  const anchor = leaf.outline.findIndex(
    (p) => closest(p, pocket.outline) < 1e-7,
  );
  assert.ok(anchor >= 0, "Return tip misses the seat");
  for (let i = 0; i <= 64; i++) {
    const lift = (Math.max(...samples) * i) / 64;
    const posed = leaf.outline.map(([x, y]) =>
      dateJumperPoint(arm.pivotX, arm.pivotY, lift, x, y),
    );
    assert.equal(
      contact(posed, pocket.outline),
      "touch",
      "Jumper tip must touch the pocket without crossing it",
    );
    const [x, y] = leaf.outline[anchor];
    assert.ok(
      Math.hypot(x - posed[anchor][0], y - posed[anchor][1]) < 1e-7,
      "Return leaf slips off its seat",
    );
  }
  samples.forEach((lift, i) => seated((tau * i) / 720 / 31, lift));
  for (const row of calendar) seated(row[2], row[6]);
}

function checkPin(driver, guard, calendar) {
  const items = driver.solid.items;
  const member = items.find((s) => s.role === "date-pin");
  assert.equal(member.step, 17, "Pin must stay on the driving wheel");
  const pin = member.solid.solid,
    shank = pin.solid;
  const arm = items.find((s) => s.step === 15).solid;
  const bore = guard.solid.tools.find(
    (t) => Math.hypot(t.x - driver.x, t.y - driver.y) < 1e-6,
  );
  const radius = shank.profile.find(
    ([, z]) => z > arm.solid.zMin + arm.solid.height,
  )[0];
  assert.ok(
    Math.hypot(shank.x, shank.y) + radius < bore.radius,
    "Pin strikes guard",
  );
  const day = plain(items.find((s) => s.step === 9).solid);
  let pause = 0,
    caught = false;
  for (const [, wheel, , , date, , , finger, post, carrier] of calendar) {
    assert.ok(
      Math.abs(finger - post) < 1e-8 && Math.abs(post - carrier) < 1e-8,
      "Date pin moved off its carrier",
    );
    const separation =
      closest(
        rotate([shank.x, shank.y], pin.rz - day.rz + post - wheel),
        day.solid.outline,
      ) - radius;
    assert.ok(separation >= -1e-6, "Upper heel crossed the post");
    if (Math.abs(post - wheel) < 1e-6 && date > 0 && date < 1) {
      assert.ok(separation < 1e-6, "Upper heel missed the post at turnover");
      caught = true;
    }
  }
  for (let i = 1; i < calendar.length; i++) {
    const row = calendar[i],
      previous = calendar[i - 1];
    if (
      Math.abs(row[8] - previous[8]) < 1e-9 &&
      row[1] > previous[1] &&
      !row[4]
    )
      pause++;
  }
  assert.ok(pause > 1 && caught, "No dwell or catch-up at the date tooth");

  const gap = (delta) =>
    closest(
      rotate([shank.x, shank.y], pin.rz - arm.rz + delta),
      arm.solid.outline,
    ) - radius;
  assert.ok(
    Math.abs(gap(0)) < 1e-6 && gap(0.02) < 0 && gap(-0.02) > 0,
    "Pin must drive the trailing flank, not the tip",
  );
}

// In the stem frame the setting lever and yoke share one working plane.
// Preload should close the gap, not let the lever slip past the follower.
function checkCam(part, samples) {
  const lever = part("setting-lever").solid.solid;
  const axle = lever.tools[0],
    arm = lever.base.items[0];
  const yoke = part("yoke").solid.solid;
  const pivot = yoke.tools[0],
    blade = yoke.base;
  assert.equal(arm.zMin, blade.zMin);
  assert.equal(arm.height, blade.height);
  const spool = part("clutch-wheel").solid.solid.items[0].base;
  const [innerRadius, inner] = spool.profile[4],
    [outerRadius, outer] = spool.profile[9];
  const depth = spool.z - (blade.zMin + blade.height);
  const width = Math.sqrt(
    Math.max(...spool.profile.map(([r]) => r)) ** 2 - depth ** 2,
  );
  const at = (angle) =>
    blade.outline.map(([x, y]) => yokePoint(pivot.x, pivot.y, angle, x, y));
  assert.equal(samples.length, 261);
  let previous = 6.3;
  for (const [i, [angle, swing, x]] of samples.entries()) {
    const cam = arm.outline.map(([u, v]) => {
      const [a, b] = rotate([u - axle.x, v - axle.y], angle);
      return [a + axle.x, b + axle.y];
    });
    const follower = at(swing);
    assert.ok(
      contact(cam, follower) !== "blocked" && nearest(cam, follower) < 0.002,
      `Cam lost its seat at ${angle}`,
    );
    assert.equal(
      contact(cam, at(swing + 0.001)),
      "blocked",
      "Yoke can bypass the cam",
    );
    assert.equal(
      contact(cam, at(swing - 0.001)),
      "clear",
      "Yoke jammed between faces",
    );

    const shoe = follower
      .filter(([, y]) => Math.abs(y) < width)
      .sort(([a], [b]) => a - b);
    const [left, y1] = shoe[0],
      [right, y2] = shoe.at(-1);
    const travel = x - 6.3;
    for (const [gap, y, r] of [
      [left - inner - travel, y1, innerRadius],
      [outer + travel - right, y2, outerRadius],
    ]) {
      assert.ok(
        gap >= -1e-7 && gap < 0.0002 && Math.hypot(y, depth) < r,
        `Shoe misses the clutch flange at ${angle}`,
      );
    }
    if (i <= 60) assert.ok(Math.abs(travel) < 1e-8, "Day press shifts clutch");
    else
      assert.ok(
        i <= 160 ? x > previous : x < previous,
        "Clutch reversed off the detent",
      );
    previous = x;
  }
}

function checkPush(inspection, part, pusher) {
  const rig = returnRig(inspection.parts);
  const pose = inspection.drivePoses.find((p) => p.id === "push").motions;
  const yoke = rig.yoke.solid.solid;
  const pivot = yoke.tools[0];
  const head = yoke.base.outline.filter(([x]) => x < -7.2);
  assert.ok(head.length > 20, "Missing round yoke end");
  for (const id of ["date-stop", "time-stop"]) {
    const travel = inspection.drivePoses.find((p) => p.id === id).motions.yoke
      .radians;
    for (const [x, y] of head) {
      const [u, v] = yokePoint(pivot.x, pivot.y, travel, x, y);
      assert.ok(Math.hypot(u - x, v - y) < 1e-6, "Yoke head leaves its socket");
    }
  }
  const lever = rig.long.solid.solid.base.items;
  const corrector = rig.short.solid;
  const [a, b] = part("day-return-springs").solid.items;
  const [wire, anchor, hook] = a.solid.solid.items;
  assert.ok(
    anchor.z > hook.z &&
      anchor.profile.at(-1)[1] > 0 &&
      hook.profile.at(-1)[1] < 0,
    "Hooks must turn in opposite directions",
  );
  const short = wire.outline,
    long = b.solid.items.find((m) => m.role === "spring-b").solid.outline;
  const [ux, uy] = [rig.ux, rig.uy];
  const global = ([x, y]) => [x * ux - y * uy, y * ux + x * uy];
  const around = ([x, y], p, angle) => {
    const [u, v] = rotate([x - p.pivotX, y - p.pivotY], angle);
    return [u + p.pivotX, v + p.pivotY];
  };
  const post = lever.find(
    (s) => s.op === "transform" && s.solid.zMin < 0.2,
  ).solid;
  const slot = part("date-dial-guard").solid.base.holes[0];

  for (let i = 0; i <= 64; i++) {
    const t = i / 64;
    const leaf = (role, path) =>
      path.map(([x, y]) => bendReturn(rig, role, pose[role].radians * t, x, y));
    const lug = ([x, y]) =>
      rotate([x, y], corrector.rz + pose["day-corrector"].radians * t).map(
        (v, j) => v + (j === 0 ? corrector.x : corrector.y),
      );
    const lip = corrector.solid.items[1].outline.map(lug);
    const foot = corrector.solid.items[2].outline.map(lug);
    const arm = lever[0].outline.map((p) =>
      around(global(p), rig.long, pose["setting-lever"].radians * t),
    );
    const pin = rotate(
      global([post.x, post.y]),
      pose["setting-lever"].radians * t,
    ).map((v, j) => v + (j === 0 ? rig.long.pivotX : rig.long.pivotY));
    const A = leaf("spring-a", short),
      B = leaf("spring-b", long);
    const clearance = closest(pin, B) - post.radius;
    assert.ok(
      contact(lip, slot) === "clear" && nearest(lip, slot) > 0.01,
      "Fold struck the date guard",
    );
    assert.ok(
      contact(foot, arm) === "clear" && nearest(foot, arm) < 0.015,
      "Setting lever lost the folded foot",
    );
    const [fixed, tip] = leaf("spring-a", [
      [anchor.x, anchor.y],
      [hook.x, hook.y],
    ]);
    const gap =
      closest(tip, corrector.solid.items[0].outline.map(lug)) -
      Math.max(...hook.profile.map(([r]) => r));
    assert.ok(
      Math.hypot(fixed[0] - anchor.x, fixed[1] - anchor.y) < 1e-8 &&
        gap >= 0 &&
        gap < 0.005 &&
        contact(A, arm) === "clear",
      "Short spring lost its anchor or notch",
    );
    assert.ok(
      clearance >= 0 && clearance < 0.005,
      "Outer spring lost the setting lever",
    );
  }
  const star = part("day-disk-star").solid.items[1].solid.outline;
  let carrying = 0;
  for (const [i, fraction] of pusher.entries()) {
    const moved = corrector.solid.items[1].outline.map((p) =>
      rotate(
        p,
        corrector.rz +
          (pose["day-corrector"].radians * i) / (pusher.length - 1),
      ).map((v, j) => v + (j === 0 ? corrector.x : corrector.y)),
    );
    const state = contact(
      moved.map((p) => rotate(p, (fraction * tau) / 14)),
      star,
    );
    assert.notEqual(
      state,
      "blocked",
      "Fold crosses weekday tooth during press",
    );
    assert.notEqual(contact(moved, star), "blocked", "Fold catches on return");
    if (state === "touch") carrying++;
  }
  assert.ok(
    carrying > 100 && pusher[0] === 0 && pusher.at(-1) === 1,
    "Weekday skipped its drive stroke",
  );
}

// The service holes turn under the dial. Their entire swept band must
// clear the fixed snap and stay inside the visible window's inner edge.
function checkDayDisk(part) {
  const snap = part("day-snap").solid;
  const [blank, star, hub] = part("day-disk-star").solid.items;
  const radius = ([x, y]) => Math.hypot(x, y);
  const teeth = star.solid.outline;
  const radii = teeth.map(radius);
  const tip = Math.max(...radii);
  const root = Math.min(...radii);
  assert.equal(radii.filter((r) => tip - r < 1e-6).length, 14);
  assert.ok(tip - radii[1] < 1e-6, "Held-tooth probe must point at the crest");
  assert.ok(root / tip > 0.71 && root / tip < 0.75, "Day star gullet depth");
  const head = plain(part("day-jumper").solid.items[0].solid).outline;
  assert.notEqual(
    contact(head, teeth),
    "blocked",
    "Jumper crosses the seated star",
  );
  assert.ok(
    Math.min(...teeth.map((p) => closest(p, head))) < 0.005,
    "Jumper misses seated star",
  );
  const rim = Math.max(...snap.outline.map(radius));
  assert.ok(rim > 1.9 && snap.zMin + snap.height < blank.base.zMin);
  const holes = blank.base.holes.slice(1);
  assert.equal(holes.length, 3);
  const sizes = holes.map((loop) => {
    const inner = Math.min(...loop.map(radius));
    const outer = Math.max(...loop.map(radius));
    assert.ok(
      inner > rim && outer < 4.4,
      "Service hole outside concealed band",
    );
    return outer - inner;
  });
  assert.ok(
    sizes[1] - sizes[0] > 0.2 && sizes[2] - sizes[1] > 0.15,
    "Unequal service punches lost",
  );
  const collar = hub.solid.solid.profile;
  const flange = collar.filter(
    ([, z]) => Math.abs(z - star.solid.zMin - star.solid.height) < 1e-7,
  );
  assert.ok(
    Math.max(...flange.map(([r]) => r)) > radius(star.solid.holes[0][0]),
    "Collar misses star",
  );
}

export function checkCalendar({ inspection, calendar, jumper, pusher, cam }) {
  const part = (id) => inspection.parts.find((p) => p.id === id);
  const driver = part("date-driving-wheel").solid;
  checkDayDisk(part);
  checkCam(part, cam);
  checkPush(inspection, part, pusher);
  checkJumper(part, jumper, calendar);
  checkPin(driver, part("date-dial-guard"), calendar);
  const jobs = [
    {
      step: 15,
      ring: part("date-dial").solid.items.find((s) => s.op === "prism"),
      column: 2,
      pitch: tau / 31,
      steps: 1,
    },
    {
      step: 9,
      ring: part("day-disk-star").solid.items.find((s) => s.op === "paint")
        .solid,
      column: 3,
      pitch: -tau / 14,
      steps: 2,
    },
  ];
  assert.equal(calendar.length, 1441);
  for (const { step, ring, column, pitch, steps } of jobs) {
    const rim = step === 15 ? ring.holes[0] : ring.outline;
    const arm = plain(driver.solid.items.find((s) => s.step === step).solid);
    const profile = arm.solid;
    assert.ok(
      profile.zMin < ring.zMin + ring.height &&
        profile.zMin + profile.height > ring.zMin,
      "No axial engagement",
    );
    let previous = 0;
    const driven = Array(steps).fill(0);
    for (const [i, sample] of calendar.entries()) {
      const [seconds, angle] = sample;
      assert.equal(seconds, 43200 + 60 * i);
      assert.ok(
        Math.abs(angle - (tau * seconds) / 86400) < 1e-7,
        "Driver is not at the indicated time",
      );
      const travel = sample[column] / pitch;
      assert.ok(
        Math.abs(travel - sample[column + 2]) < 1e-7,
        "Print detached from mechanism",
      );
      assert.ok(
        travel >= previous - 1e-8 && travel - previous < 0.3,
        "Skipped or reversed calendar step",
      );
      const blade = profile.outline.map((point) => {
        const [x, y] = rotate(
          point,
          (step === 15 ? sample[7] : angle) + arm.rz,
        );
        return [driver.x + x, driver.y + y];
      });
      const at = (position) =>
        contact(
          blade.map((xy) => rotate(xy, -pitch * position)),
          rim,
        );
      const state = at(travel);
      assert.notEqual(
        state,
        "blocked",
        `Step ${step} crosses its teeth at ${seconds}s`,
      );
      if (
        state === "touch" &&
        travel > previous + 1e-6 &&
        at(previous) === "blocked"
      )
        driven[Math.floor(previous)]++;
      if (i === 720)
        assert.ok(Math.abs(travel - 1) < 1e-7, "Midnight index missed");
      if (i === 840)
        assert.ok(Math.abs(travel - steps) < 1e-7, "02:00 index missed");
      previous = travel;
    }
    assert.ok(
      Math.abs(previous - steps) < 1e-7 && driven.every((count) => count > 5),
      `Step ${step} lost tooth contact (${driven})`,
    );
  }
  return calendar.length;
}
