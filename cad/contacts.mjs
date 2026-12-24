import { bladePoint } from "./service.mjs";
import { ratchetCycle } from "./ratchet.mjs";

const tau = 2 * Math.PI;

// The foot enters the lower plate. Only the span beyond its shoulder flexes.
export function clickCheck({ oc, parts, shapes, build, rotate, measure }) {
  const click = parts.get("click-assembly");
  const wheel = parts.get("ratchet-wheel");
  const leafSpec = click.solid;
  const nose = leafSpec.solid.base.items[1];
  const profile = nose.outline;
  const length = Math.min(...profile.map(([x]) => x));
  const cycle = ratchetCycle(click, wheel);
  const { pitch } = cycle;
  const failures = [];
  const bridge = shapes.get("train-bridge");
  const foot = shapes.get(click.id);
  const plate = shapes.get("main-plate");
  const seated = measure(oc, foot, plate, false);
  const [x, y, z] = click.datums.find((d) => d.name === "slot-foot").position;
  const probe = build(oc, {
    op: "cylinder",
    x,
    y,
    zMin: z,
    radius: 0.3,
    height: 0.62,
    bore: 0,
  });
  if (
    measure(oc, probe, plate, false).overlapVolumeMm3 > 1e-8 ||
    measure(oc, probe, foot, false).overlapVolumeMm3 < 0.02
  )
    failures.push("Foot not inside the main-plate bore");
  if (measure(oc, foot, bridge, false).minDistanceMm < 0.015)
    failures.push("Bridge traps the spring");
  const lateral = new oc.gp_Trsf();
  lateral.SetTranslation(
    new oc.gp_Vec(
      -0.012 * Math.sin(leafSpec.rz),
      0.012 * Math.cos(leafSpec.rz),
      0,
    ),
  );
  const against = new oc.BRepBuilderAPI_Transform(foot, lateral, true).Shape();
  if (measure(oc, against, plate, false).overlapVolumeMm3 < 0.001)
    failures.push("Lower landing does not support the side of the click");
  const push = new oc.gp_Trsf();
  push.SetTranslation(new oc.gp_Vec(0, 0, -0.025));
  const below = new oc.BRepBuilderAPI_Transform(foot, push, true).Shape();
  if (
    seated.minDistanceMm > 1e-5 ||
    seated.overlapVolumeMm3 > 1e-7 ||
    measure(oc, below, plate, false).overlapVolumeMm3 < 1e-4
  )
    failures.push("Click shoulders not seated on the main plate");
  function sample(fraction, lift) {
    const ratchet = rotate(
      oc,
      shapes.get(wheel.id),
      wheel.pivotX,
      wheel.pivotY,
      pitch * fraction,
    );
    const outline = profile.map(([x, y]) =>
      bladePoint(x, y, length, (-lift * tau) / 360),
    );
    const leaf = build(oc, {
      ...leafSpec,
      solid: { ...nose, outline },
    });
    return measure(oc, ratchet, leaf, false);
  }
  const rest = sample(0, 0);
  if (rest.overlapVolumeMm3 > 1e-8 || rest.minDistanceMm > 0.01)
    failures.push("Not seated at rest");
  // Require a positive common volume, not just two bounding surfaces nearby.
  const stop = sample(0.25, 0);
  if (stop.overlapVolumeMm3 < 1e-4 || sample(0.125, 0).overlapVolumeMm3 < 1e-6)
    failures.push("Missed first locking flank");
  if (sample(0.125, 1).overlapVolumeMm3 <= sample(0.125, 0).overlapVolumeMm3)
    failures.push("Unwind can cam the nose out");
  if (sample(-0.125, 0).overlapVolumeMm3 < 1e-5)
    failures.push("Missing winding ramp");

  const winding = cycle.samples.filter(
    ({ travel }, i) =>
      i % 10 === 0 ||
      Math.abs(travel - cycle.drop) < 1e-6 ||
      i === cycle.samples.length - 1,
  );
  for (const { travel, bend } of winding) {
    const m = sample(-travel, (bend * 360) / tau);
    if (m.overlapVolumeMm3 > 1e-8)
      failures.push(
        `Winding collision at ${travel.toFixed(4)} pitches: ${m.overlapVolumeMm3} mm³`,
      );
  }
  const latched = sample(cycle.backlash, 0);
  if (
    latched.minDistanceMm > 0.0001 ||
    cycle.samples.at(-1).bend > 1e-6 ||
    cycle.backlash >= 0.125 ||
    cycle.peak < 0.02
  )
    failures.push("No spring return onto locking face");
  return result(
    "click-unwind-lock",
    "Click · wind, reseat and block reverse",
    rest,
    stop,
    failures,
    `Lift ${((cycle.peak * 360) / tau).toFixed(2)}° · drop at ${cycle.drop.toFixed(3)} pitches · locks after ${((cycle.backlash * 360) / 62).toFixed(3)}° reverse · ${winding.length} B-Rep samples`,
  );
}

function result(id, name, free, blocked, failures, success) {
  return {
    id,
    name,
    phase: "Contact and release",
    status: failures.length ? "fail" : "pass",
    note: failures.join("; ") || success,
    escapeForkDistanceMm: free.minDistanceMm,
    escapeForkOverlapMm3: free.overlapVolumeMm3,
    forkBalanceDistanceMm: blocked.minDistanceMm,
    forkBalanceOverlapMm3: blocked.overlapVolumeMm3,
  };
}
