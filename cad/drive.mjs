import { posedDateJumper, posedReturns, posedYoke } from "./returns.mjs";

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

// Independent expected outputs: stem travel, clutch travel, day and date pitches, minutes set.
const commands = {
  run: [0, 0, 0, 0, 0],
  push: [-0.25, 0, 1, 0, 0],
  release: [0, 0, 1, 0, 0],
  "date-stop": [0.48, 0.55, 0, 0, 0],
  date: [0.48, 0.55, 0, 1, 0],
  "time-stop": [0.96, -0.54, 0, 0, 0],
  time: [0.96, -0.54, 0, 0, 15],
  reverse: [0.96, -0.54, 0, 0, -15],
  locked: [0.48, 0.55, 0, 0, 0],
  midnight: [0.96, -0.54, 1, 1, 60],
  rollover: [0.96, -0.54, 2, 1, 180],
  "reverse-midnight": [0.96, -0.54, 0, 0, -240],
  "return-midnight": [0.96, -0.54, 2, 1, 0],
  "repeat-midnight": [0.96, -0.54, 4, 2, 240],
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
  // Several commands leave both members at exactly the same detent.
  // Check each distinct pair of transforms once per assembly.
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
          name === "date-jumper" && joints[name]?.radians
            ? posedDateJumper(oc, build, parts.get(name), joints[name].radians)
            : name === "yoke" && joints.yoke?.radians
              ? posedYoke(oc, build, parts.get(name), joints.yoke)
              : name === "day-return-springs" && joints["spring-a"]?.radians
                ? posedReturns(oc, build, assembly.parts, joints)
                : derive(
                    moveSolid(
                      oc,
                      solids.get(name),
                      parts.get(name),
                      joints[name],
                    ),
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
      const key = JSON.stringify([
        a,
        b,
        joints[a],
        joints[b],
        joints["spring-a"],
        joints["spring-b"],
      ]);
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
      const [stem, clutch, day, date, minutes] = commands[id];
      const correction = id === "date" ? 1 : 0;
      const cannon = (minutes * tau) / 60;
      const atDate = stem === 0.48,
        atTime = stem === 0.96;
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
        angle(name, (correction * tau) / 4 - (cannon * 16) / 18);
      }
      for (const [name, value] of [
        ["setting-lever", stem < 0 ? -6 : atDate ? 10 : atTime ? 20 : 0],
        ["yoke", atDate ? 4.095594 : atTime ? -3.966598 : 0],
        ["day-corrector", stem < 0 ? 16 : 0],
      ]) {
        near(
          name,
          joints[name].radians - poses.get("run")[name].radians,
          radians(value),
        );
      }
      angle("day-disk-star", (-day * tau) / 14);
      angle("date-dial", (date * tau) / 31);
      angle("cannon-pinion", cannon);
      angle("minute-wheel", -cannon / 3);
      angle("hour-wheel", cannon / 12);
      angle("intermediate-date", -cannon / 6);
      angle("date-driving-wheel", cannon / 24);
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
      pair("clutch-wheel", "day-corrector", 0.01, 1.6);
      pair("clutch-wheel", "date-dial", atDate ? 0 : 0.1, atDate ? 0.07 : 1.2);
      if (["run", "push", "date-stop", "time-stop"].includes(id)) {
        pair("winding-stem", "crown-cap", 0, 0.001);
        pair("crown-cap", "crown-gasket", 0, 0.001);
        pair("clutch-wheel", "setting-lever-spring", 0.008, 3);
        pair("yoke", "clutch-wheel", 0, atTime || atDate ? 1e-5 : 0.001, 1e-8);
        pair("main-plate", "yoke", 0.01 - 1e-7, 0.05);
        pair("main-plate", "setting-lever", 0.01, 0.05);
        pair("setting-lever-spring", "yoke", 0.02, 0.05);
        pair("setting-lever-spring", "setting-lever", 0.02, 0.05);
        pair("setting-lever", "winding-stem", 0.02, 0.2);
        pair("yoke", "setting-lever", 0, atTime || atDate ? 1e-5 : 0.002, 1e-8);
        pair("winding-stem", "minute-wheel", 0.008, 2);
        pair("setting-lever", "day-corrector", 0, stem <= 0 ? 0.015 : 2.5);
        pair("day-return-springs", "day-corrector", 0, 0.005);
        pair(
          "day-return-springs",
          "setting-lever",
          0,
          stem <= 0 ? 0.005 : 0.13,
        );
        pair("clutch-wheel", "date-dial-guard", 0.02, 1);
      }
      if (id === "push" || id === "release" || id === "run") {
        pair(
          "day-corrector",
          "day-disk-star",
          0.008,
          id === "push" ? 0.03 : 0.12,
        );
        pair("day-corrector", "hour-wheel", 0.005, 0.75);
        pair("day-corrector", "minute-wheel", 0.01, 0.1);
        pair("day-corrector", "date-dial-guard", 0.01, 0.4);
      }

      if (minutes !== 0) {
        pair("cannon-pinion", "fourth-wheel", 0.02, 0.08);
        pair("cannon-pinion", "minute-wheel", 0, 0.15, 0.0001);
        pair("minute-wheel", "hour-wheel", 0, 0.15, 0.0001);
      }
      if (day || date || id === "reverse-midnight") {
        pair("day-disk-star", "hour-wheel", 0.008, 0.08);
        pair("date-dial", "dial-holding-ring", 0.1, 0.3);
      }
      note = `Stem ${stem} mm · clutch ${clutch} mm · ${day}/14 day · ${date}/31 date · ${minutes} min · seconds independent`;
    } else if (id === "beat") {
      const center = tau / 21600;
      angle("barrel-complete", -center / 6);
      angle("center-wheel", center);
      angle("third-wheel", -6.4 * center);
      angle("fourth-wheel", 60 * center);
      angle("escape-wheel", -tau / 30);
      pair("fourth-wheel", "escape-wheel", 0, 0.1, 0.0001);
      pair("third-wheel", "fourth-wheel", 0, 0.1, 0.0001);
      note = "One beat: 1° sweep and half a 15-tooth escape pitch";
    } else {
      const direction = id === "wind-cw" ? 1 : -1;
      angle("oscillating-weight", direction * tau);
      angle("first-reduction", -direction * tau);
      angle("second-reduction", (8.46 * tau) / 120);
      angle("ratchet-wheel", (((-8.46 * tau) / 120) * 15) / 62);
      pair("oscillating-weight", "first-reduction", 0, 0.1, 0.0001);
      pair("second-reduction", "ratchet-wheel", 0, 0.15, 0.0001);
      note = "One rotor turn · 8.46 pawl pitches · 15:62 ratchet drive";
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
