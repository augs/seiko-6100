const tau = 2 * Math.PI;

// Isolate one foot of the actual keeper so that the other two feet cannot
// hide a missing stop. The same entry scallop must serve all three feet.
export function checkKeeper(
  { oc, parts, shapes, build, measure, rotate },
  upper,
) {
  const side = upper ? "upper" : "lower";
  const part = parts.get(`${side}-diashock-spring`);
  const host = shapes.get(upper ? "balance-cock" : "main-plate");
  const spring = shapes.get(part.id);
  const { pivotX: x, pivotY: y } = part;
  const rest = measure(oc, spring, host, false);
  const failures = [];
  let minGap = Infinity,
    minCatch = Infinity;
  const lift = (shape, distance) => {
    const t = new oc.gp_Trsf();
    t.SetTranslation(new oc.gp_Vec(0, 0, upper ? distance : -distance));
    return new oc.BRepBuilderAPI_Transform(shape, t, true).Shape();
  };
  if (rest.minDistanceMm < 0.005 || rest.minDistanceMm > 0.035)
    failures.push("seating gap");
  for (let leg = 0; leg < 3; leg++) {
    const a = part.solid.rz - (leg * tau) / 3;
    const at = (b) => [x + 1.8 * Math.cos(b), y + 1.8 * Math.sin(b)];
    const tool = build(oc, {
      op: "prism",
      outline: [[x, y], at(a - 0.98), at(a + 0.98)],
      holes: [],
      zMin: 0,
      height: 5,
    });
    const foot = new oc.BRepAlgoAPI_Common(spring, tool).Shape();
    const caught = measure(oc, lift(foot, 0.07), host, false);
    minCatch = Math.min(minCatch, caught.overlapVolumeMm3);
    if (!(caught.overlapVolumeMm3 > 1e-5))
      failures.push(`foot ${leg + 1} not captured`);
    const angle = tau / 6 + (leg * tau) / 3;
    const aligned = rotate(oc, foot, x, y, angle);
    for (const h of [0, 0.07, 0.15]) {
      const m = measure(oc, lift(aligned, h), host, false);
      minGap = Math.min(minGap, m.minDistanceMm);
      if (!(
        m.minDistanceMm >= 0.003 &&
        m.minDistanceMm < 0.3 &&
        m.overlapVolumeMm3 < 1e-8
      ))
        failures.push(
          `foot ${leg + 1} at ${h} mm: gap ${m.minDistanceMm.toFixed(4)} overlap ${m.overlapVolumeMm3.toFixed(6)}`,
        );
    }
  }
  return {
    id: `${side}-diashock`,
    name: `Diashock · ${side} retention and release`,
    phase: "60°, 180°, 300°",
    escapeForkDistanceMm: rest.minDistanceMm,
    escapeForkOverlapMm3: rest.overlapVolumeMm3,
    forkBalanceDistanceMm: minGap,
    forkBalanceOverlapMm3: minCatch,
    status: failures.length ? "fail" : "pass",
    note:
      failures.join("; ") ||
      `3 feet captured · clear through one notch at 60°, 180°, 300° · min ${(1000 * minGap).toFixed(1)} µm`,
  };
}
