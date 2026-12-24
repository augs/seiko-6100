import assert from "node:assert/strict";
import { pawlGeometry, pawlPose, flexPawl } from "./pawls.mjs";

const cross = ([x, y], [u, v]) => x * v - y * u;
const rotate = (x, y, a) => [
  x * Math.cos(a) - y * Math.sin(a),
  x * Math.sin(a) + y * Math.cos(a),
];

// In the wheel's frame, test the actual stamped edges against the sawteeth.
// A correct ratio alone does not imply that either pawl touches a tooth.
export function checkPawls({ inspection, winding }) {
  const lever = inspection.parts.find((p) => p.id === "magic-lever");
  const wheel = inspection.parts.find((p) => p.id === "second-reduction");
  const g = pawlGeometry(lever, wheel);
  const eye = lever.solid.solid.items.find((m) => m.role === "pawl-eye").solid;
  assert.equal(eye.op, "revolve");
  const cam = inspection.parts
    .find((p) => p.id === "first-reduction")
    .solid.solid.items.find((s) => s.op === "cylinder");
  const clearance = Math.min(...eye.profile.map(([r]) => r)) - cam.radius;
  assert.ok(
    Math.abs(clearance - 0.03) < 1e-6,
    "Metal eye does not fit eccentric",
  );
  const guide = inspection.parts
    .find((p) => p.id === "train-bridge")
    .solid.items.find((m) => m.role === "bridge-guide").solid;
  const rim = wheel.solid.solid.base.items.find(
    (p) => p.op === "prism" && p.zMin === 2.95,
  ).outline;
  const leaf = lever.solid.solid.items.find((s) => s.role === "pawl-leaf").solid
    .solid;
  // The assembled photo locates the two contacts on different sides of
  // the wheel. A different tooth can still pass the engagement test.
  for (const [side, px, py] of [
    [1, 189, 402],
    [-1, 316, 310],
  ]) {
    const radius = ([x, y]) => Math.hypot(x - g.reach, y);
    const [x, y] = leaf.outline
      .filter(([, v]) => v * side > 0)
      .sort((a, b) => radius(a) - radius(b))[0];
    const [u, v] = rotate(x - g.reach, y, lever.solid.rz - Math.PI / 6);
    assert.ok(
      Math.hypot(234 + (u * 39) / 1.37 - px, 329 - (v * 39) / 1.37 - py) < 6,
      "Pawl seated on wrong sector",
    );
  }
  const points = leaf.outline.map(([x, y]) => [
    lever.pivotX + x * g.c - y * g.s,
    lever.pivotY + x * g.s + y * g.c,
  ]);
  const neck = Math.max(
    ...guide.profile.filter(([, z]) => z <= leaf.zMin).map(([r]) => r),
  );
  const flange = Math.min(
    ...guide.profile.filter(([r]) => r > neck).map(([, z]) => z),
  );
  assert.ok(
    neck > 0 &&
      Number.isFinite(flange) &&
      flange - (leaf.zMin + leaf.height) >= 0.1,
    "Guide flange traps the pawl",
  );
  const at = (i) => rim[(i + rim.length) % rim.length];
  const hits = [0, 0];
  assert.ok(winding.length >= 721);
  for (const [i, { motions }] of winding.entries()) {
    const l = motions["magic-lever"],
      w = motions["second-reduction"];
    const pose = pawlPose(g, l, w);
    const p = points.map(([x, y]) => {
      const [u, v] = flexPawl(g, pose, x, y);
      const [a, b] = rotate(u - lever.pivotX, v - lever.pivotY, l.radians);
      return rotate(
        a + lever.pivotX + l.translation[0] - g.x,
        b + lever.pivotY + l.translation[1] - g.y,
        -wheel.solid.rz - w.radians,
      );
    });
    const [gx, gy] = rotate(
      guide.x - g.x,
      guide.y - g.y,
      -wheel.solid.rz - w.radians,
    );
    const gaps = [Infinity, Infinity];
    for (let j = 0; j < p.length; j++) {
      const q = p[j],
        n = p[(j + 1) % p.length];
      const dx = n[0] - q[0],
        dy = n[1] - q[1];
      const t = Math.max(
        0,
        Math.min(
          1,
          ((gx - q[0]) * dx + (gy - q[1]) * dy) / (dx * dx + dy * dy || 1),
        ),
      );
      assert.ok(
        Math.hypot(gx - q[0] - t * dx, gy - q[1] - t * dy) > neck + 0.04,
        `Pawl fouls bridge guide at sample ${i}`,
      );
      if (Math.hypot(...q) > g.crest + 0.5) continue;
      const arm = leaf.outline[j][1] > 0 ? 0 : 1;
      const pitch = Math.floor(Math.atan2(q[1], q[0]) / g.pitch);
      for (let k = 3 * pitch - 3; k < 3 * pitch + 6; k++) {
        const a = at(k),
          b = at(k + 1);
        const edge = [b[0] - a[0], b[1] - a[1]];
        if (cross(a, q) >= -1e-10 && cross(q, b) >= -1e-10) {
          const clearance =
            (-cross(a, b) - cross(edge, q)) / Math.hypot(...edge);
          gaps[arm] = Math.min(gaps[arm], clearance);
        }
        const left = cross(edge, [q[0] - a[0], q[1] - a[1]]),
          right = cross(edge, [n[0] - a[0], n[1] - a[1]]);
        if (left * right < -1e-12) {
          const side = ([x, y]) =>
            cross([n[0] - q[0], n[1] - q[1]], [x - q[0], y - q[1]]);
          assert.ok(
            side(a) * side(b) >= -1e-12,
            `Pawl crosses rim at sample ${i}`,
          );
        }
      }
    }
    assert.ok(
      Math.min(...gaps) >= -1e-6 && Math.min(...gaps) < 1e-6,
      `No seated claw at sample ${i}: ${gaps}`,
    );
    if (i === 360)
      assert.ok(
        Math.max(...gaps) < 1e-6,
        `Both claws must seat at rest: ${gaps}`,
      );
    for (let n = 0; n < 2; n++) if (gaps[n] < 1e-6) hits[n]++;
  }
  assert.ok(hits.every((h) => h > 0 && h < winding.length));
  return winding.length;
}
