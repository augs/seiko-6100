import { posedYoke } from "./returns.mjs";

// Pivots and translations are in the movement frame (mm), before display explosion.
export function moveSolid(oc, shape, part, joint) {
  if (!joint) return shape;
  const trsf = new oc.gp_Trsf();
  trsf.SetTranslation(new oc.gp_Vec(...joint.translation));
  if (joint.radians !== 0) {
    const rot = new oc.gp_Trsf();
    const pivot = new oc.gp_Pnt(part.pivotX, part.pivotY, joint.axisZ);
    rot.SetRotation(
      new oc.gp_Ax1(pivot, new oc.gp_Dir(...joint.axis)),
      joint.radians,
    );
    trsf.Multiply(rot);
  }
  return new oc.BRepBuilderAPI_Transform(shape, trsf, false).Shape();
}

const tau = 2 * Math.PI;
const radians = (degrees) => (degrees * tau) / 360;

// Independent expected outputs: stem travel, clutch travel, minutes set.
const commands = {
  run: [0, 0, 0],
  "time-stop": [0.96, -0.54, 0],
  time: [0.96, -0.54, 15],
  reverse: [0.96, -0.54, -15],
};

export const requiredDrives = [
  ...Object.keys(commands),
  "wind-cw",
  "wind-ccw",
  "beat",
];

export function driveChecks(
  oc,
  assembly,
  parts,
  solids,
  measurePair,
  progress,
  build,
  derive = (shape) => shape,
) {
  const poses = new Map(assembly.drivePoses.map((p) => [p.id, p.motions]));
  const measured = new Map();
  return new Map(requiredDrives.map((id) => ["drive-" + id, () => check(id)]));

  function check(id) {
    progress?.(`Drive ${id}`);
    const joints = poses.get(id);
    const failures = [];
    let min = Infinity,
      max = 0;
    const moved = new Map();
    const shape = (name) => {
      if (!moved.has(name))
        moved.set(
          name,
          name === "yoke" && joints.yoke?.radians
            ? posedYoke(oc, build, parts.get(name), joints.yoke)
            : derive(
                moveSolid(oc, solids.get(name), parts.get(name), joints[name]),
                solids.get(name),
                "move",
                joints[name] ?? null,
                parts.get(name).pivotX,
                parts.get(name).pivotY,
              ),
        );
      return moved.get(name);
    };
    const pair = (a, b, low, high, volume = 1e-5) => {
      const key = JSON.stringify([a, b, joints[a], joints[b]]);
      if (!measured.has(key))
        measured.set(key, measurePair(oc, shape(a), shape(b), false));
      const m = measured.get(key);
      const d = m.minDistanceMm;
      min = Math.min(min, d);
      max = Math.max(max, m.overlapVolumeMm3);
      if (!(d >= low && d <= high && m.overlapVolumeMm3 <= volume))
        failures.push(
          `${a} ↔ ${b}: gap ${d.toFixed(5)} mm, overlap ${m.overlapVolumeMm3.toFixed(7)} mm³`,
        );
    };
    function near(name, actual, expected) {
      if (!(Math.abs(actual - expected) < 1e-7))
        failures.push(`${name}: ${actual} expected ${expected}`);
    }
    const angle = (name, value) => near(name, joints[name]?.radians, value);
    let note;
    if (!joints) failures.push(`Missing CAD drive sample ${id}`);
    else if (commands[id]) {
      const [stem, clutch, minutes] = commands[id];
      const cannon = (minutes * tau) / 60;
      const atTime = stem === 0.96;
      const windSpin = id === "run" ? tau : 0;
      for (const [name, travel] of [
        ["winding-stem", stem],
        ["crown-cap", stem],
        ["crown-gasket", stem],
        ["clutch-wheel", clutch],
      ]) {
        const joint = joints[name];
        const axis = [Math.cos(radians(-150)), Math.sin(radians(-150)), 0];
        axis.forEach((v, i) => {
          near(`${name} axis`, joint.axis[i], v);
          near(
            `${name} travel`,
            joint.translation[i] - poses.get("run")[name].translation[i],
            travel * v,
          );
        });
        angle(name, windSpin - (cannon * 16) / 18);
      }
      for (const [name, value] of [
        ["setting-lever", atTime ? 20 : 0],
        ["yoke", atTime ? -3.966598 : 0],
      ]) {
        near(
          name,
          joints[name].radians - poses.get("run")[name].radians,
          radians(value),
        );
      }
      angle("cannon-pinion", cannon);
      angle("minute-wheel", -cannon / 3);
      angle("hour-wheel", cannon / 12);
      for (const name of [
        "fourth-wheel",
        "center-wheel",
        "barrel-complete",
        "escape-wheel",
      ]) {
        if (joints[name]) failures.push(`Setting must not backdrive ${name}`);
      }
      pair("winding-stem", "clutch-wheel", 0.01, 0.04);
      pair("clutch-wheel", "minute-wheel", atTime ? 0 : 0.2, atTime ? 0.06 : 2);
      if (["run", "time-stop"].includes(id)) {
        pair("winding-stem", "crown-cap", 0, 0.001);
        pair("crown-cap", "crown-gasket", 0, 0.001);
        pair("clutch-wheel", "setting-lever-spring", 0.008, 3);
        pair("yoke", "clutch-wheel", 0, atTime ? 1e-5 : 0.001, 1e-8);
        pair("main-plate", "yoke", 0.01 - 1e-7, 0.05);
        pair("main-plate", "setting-lever", 0.01, 0.05);
        pair("setting-lever-spring", "yoke", 0.02, 0.05);
        pair("setting-lever-spring", "setting-lever", 0.02, 0.05);
        pair("setting-lever", "winding-stem", 0.02, 0.2);
        pair("yoke", "setting-lever", 0, atTime ? 1e-5 : 0.002, 1e-8);
        pair("winding-stem", "minute-wheel", 0.008, 2);
      }
      if (minutes !== 0) {
        pair("cannon-pinion", "fourth-wheel", 0.02, 0.08);
        pair("cannon-pinion", "minute-wheel", 0, 0.15, 0.0001);
        pair("minute-wheel", "hour-wheel", 0, 0.15, 0.0001);
      }
      note = `Stem ${stem} mm · clutch ${clutch} mm · ${minutes} min · seconds independent`;
    } else if (id === "beat") {
      const center = tau / 21600;
      angle("barrel-complete", -center / 7);
      angle("center-wheel", center);
      angle("third-wheel", -8 * center);
      angle("fourth-wheel", 60 * center);
      angle("escape-wheel", -tau / 30);
      pair("fourth-wheel", "escape-wheel", 0, 0.1, 0.0001);
      pair("third-wheel", "fourth-wheel", 0, 0.1, 0.0001);
      note = "One beat: 1° sweep and half a 15-tooth escape pitch";
    } else {
      const expected = id === "wind-cw" ? (tau * 34) / 52 : 0;
      const expectedCrown = id === "wind-cw" ? -tau : 0;
      angle("arbor", expected);
      angle("ratchet-wheel", expected);
      angle("ratchet-screw", expected);
      pair("train-bridge", "ratchet-wheel", 0.025, 0.2);
      if (parts.has("crown-wheel")) {
        angle("crown-wheel", expectedCrown);
        pair("train-bridge", "crown-wheel", 0.005, 0.04);
        pair("crown-wheel", "ratchet-wheel", 0, 0.1, 0.0001);
        note =
          id === "wind-cw"
            ? "One CW crown turn · 34T crown drives 52T ratchet"
            : "One CCW crown turn · Breguet clutch freewheels";
      } else {
        note =
          id === "wind-cw"
            ? "Automatic winding impulse drives 52T ratchet wheel"
            : "Automatic ratchet freewheel check";
      }
    }
    return {
      id: `drive-${id}`,
      name: `Drive · ${id}`,
      phase: "Kinematic command + B-Rep fits",
      status: failures.length ? "fail" : "pass",
      note: failures.join("; ") || note,
      escapeForkDistanceMm: Number.isFinite(min) ? min : 0,
      escapeForkOverlapMm3: max,
      forkBalanceDistanceMm: 0,
      forkBalanceOverlapMm3: 0,
    };
  }
}
