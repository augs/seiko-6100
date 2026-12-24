// The short coil follows the corrector tab, the longer outer leaf
// bears on the lever. These are prescribed deflections, not force laws.
export function returnRig(parts) {
  const part = (id) => parts.find((p) => p.id === id);
  const [ux, uy] = part("winding-stem").datums.find(
    (d) => d.name === "stem-axis",
  ).direction;
  const short = part("day-corrector"),
    long = part("setting-lever");
  return { ux, uy, short, long, yoke: part("yoke") };
}

export function bendReturn(rig, role, angle, x, y) {
  if (!angle) return [x, y];
  const { ux, uy, short, long } = rig;
  if (role === "yoke") {
    const { x: cx, y: cy } = rig.yoke.solid.solid.tools[0];
    const [u, v] = yokePoint(cx, cy, angle, x * ux + y * uy, y * ux - x * uy);
    return [u * ux - v * uy, u * uy + v * ux];
  }
  const a = role === "spring-a";
  const { pivotX: cx, pivotY: cy } = a ? short : long;
  let distance;
  if (a) {
    const dx = x - cx,
      dy = y - cy;
    const theta =
      (Math.atan2(dy * ux - dx * uy, dx * ux + dy * uy) * 180) / Math.PI;
    // Unwrap at the open sector; both bent ends move as rigid pins.
    distance = ((theta < -90 ? theta + 360 : theta) + 64) / 280;
  } else distance = (x * ux + y * uy - 0.5) / 9.4;
  const t = Math.min(1, Math.max(0, distance));
  const bend = angle * t * t * (3 - 2 * t);
  const c = Math.cos(bend),
    s = Math.sin(bend);
  // Allow the coil to contract as its working arc grows.
  const dr = a
    ? (0.4 * 1.05 * angle * 6 * t * (1 - t)) /
      ((280 * Math.PI) / 180 + angle * 6 * t * (1 - t))
    : 0;
  const scale = dr ? 1 - dr / Math.hypot(x - cx, y - cy) : 1;
  return [
    cx + scale * ((x - cx) * c - (y - cy) * s),
    cy + scale * ((x - cx) * s + (y - cy) * c),
  ];
}

// The tail's round head is locked in a plate pocket. Only the shoe follows the full
// rotation; the two ends of the flexible span have zero relative slope.
export function yokePoint(cx, cy, angle, x, y) {
  const t = Math.max(0, Math.min(1, (4.65 - x) / 9.3));
  const a = angle * (1 - t * t * (3 - 2 * t)),
    c = Math.cos(a),
    s = Math.sin(a);
  return [cx + (x - cx) * c - (y - cy) * s, cy + (x - cx) * s + (y - cy) * c];
}

export function posedYoke(oc, build, part, joint) {
  const body = part.solid.solid,
    bore = body.tools[0];
  const outline = body.base.outline.map(([x, y]) =>
    yokePoint(bore.x, bore.y, joint.radians, x, y),
  );
  return build(oc, {
    ...part.solid,
    solid: { ...body, base: { ...body.base, outline } },
  });
}

// The two edges of the narrow arm run from the fixed crescent to the
// moving head. Leave the mounting holes and screw seats stationary.
export function weekdayPoint(x, y, shift) {
  return Math.hypot(x, y) < 5 ? [x + shift[0], y + shift[1]] : [x, y];
}

export function posedJumper(oc, build, part, shift) {
  const [leaf, screws] = part.solid.items;
  const base = leaf.solid.base;
  const outline = base.outline.map(([x, y]) => weekdayPoint(x, y, shift));
  return build(oc, {
    op: "fuse",
    items: [{ ...leaf.solid, base: { ...base, outline } }, screws],
  });
}

// Resolve the hairpin in the stem frame. The roller turns rigidly about
// the post; the two limbs share the bend and the keyhole end stays seated.
export function dateJumperPoint(px, py, angle, x, y) {
  const dx = x - px,
    dy = y - py;
  const along = (-Math.sqrt(3) / 2) * dx - 0.5 * dy;
  const across = 0.5 * dx - (Math.sqrt(3) / 2) * dy;
  const ease = (u) => {
    const t = Math.min(1, Math.max(0, u));
    return t * t * (3 - 2 * t);
  };
  const fold = 0.35;
  const reach = 2.15;
  const leaf = across < -1.68 - 0.15 * along;
  const travel = leaf
    ? fold * ease((along + 1.7) / (reach + 1.7))
    : 1 - (1 - fold) * ease((along - 0.62) / (reach - 0.62));
  const a = angle * travel,
    c = Math.cos(a),
    sn = Math.sin(a);
  return [px + (x - px) * c - (y - py) * sn, py + (x - px) * sn + (y - py) * c];
}

export function posedDateJumper(oc, build, part, angle) {
  const [leaf, nose] = part.solid.items;
  const bend = ([x, y]) =>
    dateJumperPoint(part.pivotX, part.pivotY, angle, x, y);
  const [x, y] = bend([nose.x, nose.y]);
  return build(oc, {
    ...part.solid,
    items: [
      {
        ...leaf,
        outline: leaf.outline.map(bend),
        holes: leaf.holes.map((h) => h.map(bend)),
      },
      { ...nose, x, y },
    ],
  });
}

export function posedReturns(oc, build, parts, motions) {
  const rig = returnRig(parts);
  const source = parts.find((p) => p.id === "day-return-springs").solid;
  function pose(s, role) {
    if (s.items) return { ...s, items: s.items.map((i) => pose(i, role)) };
    if (s.solid) return { ...s, solid: pose(s.solid, s.role ?? role) };
    if (role !== "spring-a" && role !== "spring-b") return s;
    if (s.op === "revolve") {
      const [x, y] = bendReturn(rig, role, motions[role].radians, s.x, s.y);
      return { ...s, x, y };
    }
    return {
      ...s,
      outline: s.outline.map(([x, y]) =>
        bendReturn(rig, role, motions[role].radians, x, y),
      ),
    };
  }
  return build(oc, pose(source, ""));
}
