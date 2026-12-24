// Yoke flexure in the keyless works. These are prescribed deflections, not force laws.
export function returnRig(parts) {
  const part = (id) => parts.find((p) => p.id === id);
  const stem = part("winding-stem");
  const axis = stem?.datums?.find((d) => d.name === "stem-axis");
  if (!axis) return null;
  const [ux, uy] = axis.direction;
  return { ux, uy, long: part("setting-lever"), yoke: part("yoke") };
}

export function bendReturn(rig, role, angle, x, y) {
  if (!angle || !rig) return [x, y];
  const { ux, uy } = rig;
  if (role === "yoke" && rig.yoke) {
    const { x: cx, y: cy } = rig.yoke.solid.solid.tools[0];
    const [u, v] = yokePoint(cx, cy, angle, x * ux + y * uy, y * ux - x * uy);
    return [u * ux - v * uy, u * uy + v * ux];
  }
  return [x, y];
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
