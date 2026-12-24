// Work in the eccentric eye's rotating frame. A seated claw follows
// one root; the return claw has to clear the crest before changing roots.
export function pawlGeometry(lever, wheel) {
  const rim = wheel.solid.solid.base.items.find(
    (p) => p.op === "prism" && p.zMin === 2.95,
  ).outline;
  const radii = rim.map(([x, y]) => Math.hypot(x, y));
  const root = Math.min(...radii),
    crest = Math.max(...radii);
  const x = wheel.pivotX - lever.pivotX,
    y = wheel.pivotY - lever.pivotY;
  const reach = Math.hypot(x, y);
  return {
    x: wheel.pivotX,
    y: wheel.pivotY,
    reach,
    c: x / reach,
    s: y / reach,
    pitch: (Math.PI * 2) / (rim.length / 3),
    root,
    crest,
  };
}

const smooth = (t) => {
  const u = Math.max(0, Math.min(1, t));
  return u * u * (3 - 2 * u);
};

// The two release intervals do not overlap. This prescribes a handoff,
// not the elastic force required to achieve it.
export function pawlPose(g, lever, wheel) {
  const [dx, dy] = lever.translation;
  const travel = (wheel.radians - lever.radians) / g.pitch;
  const fraction = travel - Math.floor(travel);
  const shift = Math.hypot(g.reach * g.c - dx, g.reach * g.s - dy) - g.reach;
  function tip(start) {
    const u = (fraction - start) / 0.4;
    const angle = (fraction - smooth((u - 0.2) / 0.6)) * g.pitch;
    const lift = smooth(u / 0.2) * smooth((1 - u) / 0.2);
    const scale = 1 + ((g.crest + 0.005 - g.root) * lift) / g.root;
    return { c: scale * Math.cos(angle), s: scale * Math.sin(angle), lift };
  }
  return { pull: tip(0.05), push: tip(0.55), shift };
}

// With 514 002 removed the stamping relaxes. Invert the smooth seating
// displacement in the eye frame, starting from the same baked vertices.
export function releasePawl(g, set, x, y) {
  const u = x - g.x,
    v = y - g.y;
  const along = g.reach + u * g.c + v * g.s;
  const [start, span] = set;
  if (along <= start) return [x, y];
  const side = v * g.c - u * g.s > 0 ? 2 : 4;
  const dx = set[side],
    dy = set[side + 1];
  let blend = smooth((along - start) / span);
  for (let i = 0; i < 4; i++)
    blend = smooth((along - dx * blend - start) / span);
  return [x - blend * (dx * g.c - dy * g.s), y - blend * (dx * g.s + dy * g.c)];
}

export function flexPawl(g, pose, x, y) {
  const u = x - g.x,
    v = y - g.y;
  const blend = smooth(
    (g.reach + u * g.c + v * g.s - 1.7) / (g.reach - 3.5 - 1.7),
  );
  if (!blend) return [x, y];
  const tip = v * g.c - u * g.s > 0 ? pose.pull : pose.push;
  return [
    x + blend * (g.c * pose.shift + (tip.c - 1) * u - tip.s * v),
    y + blend * (g.s * pose.shift + tip.s * u + (tip.c - 1) * v),
  ];
}
