import { bladePoint } from "./service.mjs";

const tau = 2 * Math.PI;
const cross = (a, b, c) =>
  (b[0] - a[0]) * (c[1] - a[1]) - (b[1] - a[1]) * (c[0] - a[0]);
const rotate = (x, y, a) => [
  x * Math.cos(a) - y * Math.sin(a),
  x * Math.sin(a) + y * Math.cos(a),
];

// Follow the connected, least-bent contact branch. A tooth can separate
// the bent and seated branches even when both poses are individually clear.
export function ratchetCycle(click, ratchet) {
  const leaf = click.solid;
  const rim = ratchet.solid.solid.base.outline;
  const profile = leaf.solid.base.items[1].outline;
  const length = Math.min(...profile.map((p) => p[0]));
  const count = ratchet.dimensions.find(
    (d) => d.name === "Ratchet tooth count",
  ).mm;
  const pitch = tau / count;
  const start = ratchet.solid.rz;
  const tip = click.datums.find((d) => d.name === "click-tip").position;
  const index = Math.floor(
    (Math.atan2(tip[1] - ratchet.pivotY, tip[0] - ratchet.pivotX) - start) /
      pitch,
  );
  const pointsPerTooth = rim.length / count;
  const sector = Array.from(
    { length: 5 * pointsPerTooth + 1 },
    (_, i) => rim[((index - 2 + count) * pointsPerTooth + i) % rim.length],
  );
  const origin = [0, 0];
  function blocked(travel, bend) {
    const blade = profile.map(([x, y]) => {
      const [u, v] = rotate(...bladePoint(x, y, length, -bend), leaf.rz);
      return rotate(
        u + leaf.x - ratchet.pivotX,
        v + leaf.y - ratchet.pivotY,
        travel * pitch - start,
      );
    });
    for (let j = 1; j < sector.length; j++) {
      const a = sector[j - 1],
        b = sector[j];
      for (let i = 0; i < blade.length; i++) {
        const p = blade[i],
          q = blade[(i + 1) % blade.length];
        if (
          cross(origin, a, p) >= 0 &&
          cross(origin, p, b) >= 0 &&
          cross(a, b, p) >= 0
        )
          return true;
        if (
          cross(a, b, p) * cross(a, b, q) < 0 &&
          cross(p, q, a) * cross(p, q, b) < 0
        )
          return true;
      }
    }
    return false;
  }
  const samples = [];
  const increment = tau / 12000;
  let bend = 0,
    peak = 0,
    drop;
  for (let i = 0; i <= 192; i++) {
    const travel = i / 128;
    const before = bend;
    while (blocked(travel, bend)) {
      bend += increment;
      if (bend > tau / 36)
        throw new Error("Click cannot clear winding flank within 10°");
    }
    while (bend > increment / 2 && !blocked(travel, bend - increment))
      bend -= increment;
    if (before - bend > tau / 360) {
      drop = travel;
      samples.push({ travel, bend: before });
      samples.push({ travel, bend });
      break;
    }
    peak = Math.max(peak, bend);
    samples.push({ travel, bend });
  }
  if (!drop) throw new Error("Click did not fall behind the next tooth");
  // Spring torque takes up backlash. Stop at first contact, never inside a tooth.
  let lo = 0,
    hi = 0.25;
  for (let i = 0; i < 18; i++) {
    const mid = (lo + hi) / 2;
    if (blocked(-mid, 0)) hi = mid;
    else lo = mid;
  }
  const catchTravel = 1 - lo;
  for (let i = 1; i <= 24; i++) {
    const travel = drop + ((catchTravel - drop) * i) / 24;
    while (bend > increment / 2 && !blocked(travel, bend - increment))
      bend -= increment;
    if (blocked(travel, bend))
      throw new Error("Click failed to return to its seat");
    samples.push({ travel, bend: Math.max(0, bend) });
  }
  const at = (fraction) => {
    const k = Math.min(
      samples.length - 1,
      Math.max(0, fraction * (samples.length - 1)),
    );
    const a = samples[Math.floor(k)],
      b = samples[Math.ceil(k)],
      t = k - Math.floor(k);
    return {
      wheel: -pitch * (a.travel + t * (b.travel - a.travel)),
      lift: a.bend + t * (b.bend - a.bend),
    };
  };
  return { at, pitch, peak, drop, backlash: lo, samples };
}
