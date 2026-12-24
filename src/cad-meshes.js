import * as T from "three";
import { packRibbon } from "./spring-pack.js";
import { imprint } from "./marks.js";
import { bendReturn, returnRig } from "../cad/returns.mjs";
import { bendClick, deform } from "./service-motion.js";
import { ratchetCycle } from "../cad/ratchet.mjs";
import { smoothNormals } from "./normals.js";

const deformingParts = new Set([
  "yoke",
  "pallet-screws",
  "click-assembly",
  "upper-diashock-spring",
  "lower-diashock-spring",
]);
const deformingRoles = new Set(["hairspring", "mainspring"]);

// Pieces bent in place need private buffers; the rest share the bundle's.
export const deforms = (id, role) =>
  deformingParts.has(id) || deformingRoles.has(role);

export function cadGeometry(piece, movable = false) {
  piece.normals ??= smoothNormals(piece.positions, piece.indices);
  const geo = new T.BufferGeometry();
  const own = (array) => (movable ? array.slice() : array);
  geo.setAttribute("position", new T.BufferAttribute(own(piece.positions), 3));
  geo.setAttribute("normal", new T.BufferAttribute(own(piece.normals), 3));
  geo.setIndex(new T.BufferAttribute(piece.indices, 1));
  return geo;
}

// All motions use the same unscaled millimetre coordinates as Open CASCADE.
const axis = new T.Vector3();
const lever = new T.Vector3();
export function poseJoint(pivot, origin, joint, explode = 0) {
  pivot.position.copy(origin);
  pivot.position.z += explode;
  const q = pivot.quaternion.setFromAxisAngle(
    axis.fromArray(joint.axis),
    joint.radians,
  );
  pivot.position.z += joint.axisZ;
  pivot.position
    .add(lever.set(0, 0, -joint.axisZ).applyQuaternion(q))
    .add(axis.fromArray(joint.translation));
}

// Stainless is lighter and cooler than the photographs' warm, tarnished nickel.
// Brass, jewels and blackened parts fall outside the range and keep their hue.
function stainless(color) {
  const rgb = [color >> 16, (color >> 8) & 255, color & 255];
  const high = Math.max(...rgb);
  if (high < 150 || high - Math.min(...rgb) > 0.2 * high) return color;
  const light = 0.3 * rgb[0] + 0.59 * rgb[1] + 0.11 * rgb[2];
  const lifted = light + 0.42 * (255 - light);
  return [0.992, 1, 1.004].reduce(
    (hex, tint) => (hex << 8) | Math.min(255, Math.round(lifted * tint)),
    0,
  );
}

export function metal(id, piece) {
  const { color, finish } = surface(id, piece);
  return { color: finish >= 13 ? stainless(color) : color, finish };
}

function surface(id, piece) {
  const { color, role, step } = piece;
  if (role === "cover") return { color: 0xf4c66a, finish: 12 };
  if (color === 0xf25e9b) return { color: 0x943462, finish: 30 };
  // Pallet stones share the roller jewel's ruby.
  if (color === 0xe84b8a) {
    const bearing =
      id === "train-bridge" || id === "main-plate" || id.endsWith("-cock");
    return { color: bearing ? 0x7d214d : 0xdf4480, finish: 11 };
  }
  if (id === "pallet-fork") {
    if (role === "guard-dart") return { color: 0xc6bda6, finish: 14 };
    if (role === "pivot") return { color: 0xbcbab1, finish: 15 };
    if (!role) return { color: 0xc2bca7, finish: 34 };
  }
  if (id === "first-reduction" && color === 0xbe9b69)
    return { color: 0xbab8aa, finish: 24 };
  if (id === "first-reduction-holder") return { color: 0xc5bca1, finish: 14 };
  if (role === "bridge-guide") return { color: 0xd9d4c1, finish: 14 };
  if (
    ["cannon-pinion", "minute-wheel", "hour-wheel", "clutch-wheel"].includes(id)
  )
    return { color: 0xb1afa4, finish: 14 };
  if (id === "date-driving-wheel" && role !== "date-pin")
    return { color: 0xc1bdac, finish: 14 };
  if (
    id === "date-jumper" ||
    id === "yoke" ||
    (id === "setting-lever-spring" && step === 51)
  )
    return { color: 0xc2bfae, finish: 34 };
  if (id === "day-corrector") return { color, finish: 33 };
  if (id === "second-reduction") return { color: 0xcac8b9, finish: 31 };
  if (id === "ratchet-wheel" || id === "crown-wheel")
    return { color: 0xd0cebf, finish: 25 };
  if (id === "oscillating-weight" && color === 0x333843)
    return { color: 0x30343a, finish: role === "bearing-cage" ? 22 : 29 };
  if (id === "oscillating-weight" && !role && color === 0xb4bac4)
    return { color: 0xbdbba9, finish: 26 };
  if (role === "pawl-eye") return { color: 0xe2d8b7, finish: 14 };
  if (role === "pawl-leaf") return { color: 0xd0cebb, finish: 15 };
  if (id === "eccentric-dial-pins") return { color: 0xc6c2af, finish: 14 };
  if (id === "main-plate" && !role) return { color: 0xc9c7bb, finish: 35 };
  if (id === "crown-gasket") return { color, finish: 9 };
  if (role === "star-collar") return { color: 0x868578, finish: 14 };
  if (id === "day-snap") return { color: 0x696961, finish: 15 };
  if (id === "day-disk-star" && color === 0xa3a19d)
    return { color: 0x797970, finish: 15 };
  if (id === "day-disk-star" || id === "date-dial")
    return { color: 0xf4f0e1, finish: 9 };
  if (role === "stud" || color === 0xb0afa7)
    return { color: 0xb6b5aa, finish: 14 };
  if (role === "regulator-face") return { color: 0x242728, finish: 22 };
  if (role === "regulator-edge") return { color: 0xf4f2db, finish: 18 };
  if (role === "drum-wall") return { color: 0xe7b553, finish: 23 };
  if (role === "curb-pins") return { color: 0xf0d17e, finish: 14 };
  if (role === "hairspring") return { color: 0xbab9ab, finish: 19 };
  if (role === "arbor") return { color: 0xb1a995, finish: 32 };
  if (role === "mainspring") return { color: 0x8294a6, finish: 19 };
  if (role === "rim") return { color: 0xd7aa50, finish: 21 };
  if (role === "collet" || (id === "barrel-complete" && role !== "arbor"))
    return { color: 0xf0b551, finish: 20 };
  if (id === "escape-wheel" && role !== "pivot")
    return { color: 0xd5cdb5, finish: 14 };
  if (
    ["staff", "pivot", "banking"].includes(role) ||
    [0xd8dde6, 0xe4e8f0].includes(color)
  )
    return { color: 0xe3e8f2, finish: 18 };
  if (role === "bearing-head") return { color: 0xaba99b, finish: 27 };
  if (id === "ratchet-screw") return { color: 0xe0dcce, finish: 28 };
  const isQuartzPart = id.startsWith("a710-") || id.startsWith("s8f56-");
  if (isQuartzPart) {
    if (color === 0xd83868 || color === 0xe84b8a)
      return { color: 0xbf245e, finish: 11 };
    if (
      color === 0x145338 ||
      color === 0x165b3e ||
      color === 0x1d6b4a ||
      color === 0x195e40
    )
      return { color: 0x165b3e, finish: 36 };
    if (color === 0x2c8c5e || color === 0x2a7d56)
      return { color: 0x2e9463, finish: 38 };
    if (color === 0x1d2d4c) return { color: 0x182b4d, finish: 37 };
    if (color === 0xc86e34 || color === 0xb85e28)
      return { color: 0xc86e34, finish: 21 };
    if (
      [
        0x1e222a, 0x1a1e26, 0x2b303a, 0x4a5568, 0x525965, 0xf4f6f9, 0xf2f4f8,
        0xefece4, 0x9c7648, 0xe04f44, 0x2e3440,
      ].includes(color)
    )
      return { color, finish: 9 };
    if (
      [
        0xf0c24b, 0xe8be50, 0xe0ba58, 0xe4c368, 0xdfba58, 0xe8c86e, 0xd8a63a,
        0xd8b85c, 0xdeb958, 0xd8b454, 0xe4c776, 0xe2c16b, 0xd8bd74, 0xc49a3e,
      ].includes(color)
    )
      return { color, finish: 20 };
    if (id === "s8f56-plate" || id === "a710-plate")
      return { color: 0xc9c7bb, finish: 35 };
    if (
      [
        "s8f56-train-bridge",
        "s8f56-cal-plate",
        "s8f56-circuit-cover",
        "a710-train-bridge",
        "a710-circuit-supporter",
        "a710-dual-time-plate",
        "a710-center-cock",
      ].includes(id)
    )
      return { color: 0xc9c7bb, finish: 13 };
    if (id.includes("battery") && color === 0xdce1e8)
      return { color: 0xd8dde5, finish: 25 };
    return { color, finish: 14 };
  }
  if (
    !["oscillating-weight", "date-dial-guard-6106"].includes(id) &&
    [6, 8, 10, 18, 20, 26, 28, 30, 32, 37, 47, 50].includes(step)
  )
    return { color: 0xd3d1c4, finish: 17 };
  if (role === "weight") return { color: 0xada99b, finish: 16 };
  if (
    id.endsWith("diashock-spring") ||
    color === 0xdfb054 ||
    [0x6f665b, 0xc5a87d, 0xb59b71, 0xbe9b69, 0xe4b254].includes(color)
  )
    return { color: 0xf2b853, finish: 14 };
  if (color === 0xcbc6b8 || role === "bearing-core")
    return { color: 0xb2b2a9, finish: 14 };
  if (
    id.endsWith("-cock") ||
    id === "train-bridge" ||
    id === "oscillating-weight"
  )
    return { color: 0xc9c7bb, finish: 13 };
  return {
    color,
    finish: id.includes("lever") || id.includes("stem") ? 15 : 14,
  };
}

// Flex only the ribbon. The innermost section follows the collet and the
// terminal section remains fixed at the stud. Positions at rest are the bake.
export function flex(mesh, origin, angle) {
  if (mesh.userData.flex === angle) return;
  mesh.userData.flex = angle;
  const p = mesh.geometry.attributes.position;
  const rest = (mesh.userData.rest ??= p.array.slice());
  const normal = mesh.geometry.attributes.normal;
  const restNormal = (mesh.userData.restNormal ??= normal.array.slice());
  for (let i = 0; i < p.count; i++) {
    const x = rest[3 * i] - origin.x,
      y = rest[3 * i + 1] - origin.y;
    const r = Math.hypot(x, y);
    const t = T.MathUtils.clamp((r - 0.51) / 2.46, 0, 1);
    const a = angle * (1 - t * t * (3 - 2 * t));
    const c = Math.cos(a),
      s = Math.sin(a);
    // Conserve local arc length to first order: added angular travel
    // contracts each active coil. The collet and terminal radii stay fixed.
    const stretch = 1 / (1 + (6 * angle * t * (1 - t)) / (2 * Math.PI * 13));
    normal.setXY(
      i,
      c * restNormal[3 * i] - s * restNormal[3 * i + 1],
      s * restNormal[3 * i] + c * restNormal[3 * i + 1],
    );
    p.setXY(
      i,
      origin.x + stretch * (c * x - s * y),
      origin.y + stretch * (s * x + c * y),
    );
  }
  p.needsUpdate = true;
  normal.needsUpdate = true;
}

function benchLayer(id, role) {
  if (id === "balance-complete") {
    if (role === "rim") return "rim";
    if (role === "roller" || role === "staff") return "roller";
    return "spring";
  }
  if (role === "curb-pins") return "spring";
  if (role === "banking" || id === "pallet-fork") return "fork";
  if (id === "escape-wheel") return "escape";
}

// Rotate each screw of a multi-screw part about its own axis.
export function turnScrews(mesh, axes, angle) {
  const c = Math.cos(angle),
    s = Math.sin(angle);
  const turn = (x, y, z) => {
    const [ax, ay] = axes.reduce((best, a) =>
      Math.hypot(x - a[0], y - a[1]) < Math.hypot(x - best[0], y - best[1])
        ? a
        : best,
    );
    return [
      ax + (x - ax) * c - (y - ay) * s,
      ay + (x - ax) * s + (y - ay) * c,
      z,
    ];
  };
  deform(mesh, angle, turn, 0);
}

function flexReturn(mesh, rig, motions) {
  const role = mesh.userData.cadId === "yoke" ? "yoke" : mesh.userData.role;
  const angle = motions?.[role]?.radians ?? 0;
  const bend = (x, y, z) => [...bendReturn(rig, role, angle, x, y), z];
  deform(mesh, angle, bend, 0);
}

// Bend the sprung pieces in place. Returns false for rigid pieces.
export function deformPiece(mesh, origin, motions, rig, springPack) {
  const { cadId: id, role } = mesh.userData;
  if (id === "yoke" && rig) flexReturn(mesh, rig, motions);
  else if (role === "mainspring" && springPack)
    packRibbon(mesh, origin, springPack);
  else return false;
  return true;
}

// The click blade runs from its pivot to the tip that rides the ratchet.
export function clickBlade(parts, origin) {
  const click = parts.find((p) => p.id === "click-assembly");
  const tip = click?.datums?.find((d) => d.name === "click-tip");
  if (!tip) return { angle: 0, length: 1 };
  const [x, y] = tip.position;
  return {
    angle: Math.atan2(y - origin.y, x - origin.x),
    length: Math.hypot(x - origin.x, y - origin.y),
  };
}

// The isolated CAD study includes recoil. With the pinion engaged, use
// wheel travel directly and repeat the forward stroke after the first snap.
export function windingLift({ samples, drop, pitch }, radians) {
  const travel = -radians / pitch;
  const phase = travel - Math.max(0, Math.floor(travel - drop) + 1);
  const k = Math.max(0, phase / samples[1].travel);
  const i = Math.floor(k);
  return samples[i].bend + (k - i) * (samples[i + 1].bend - samples[i].bend);
}

export class CadMeshes {
  constructor(world, bundle, named) {
    this.world = world;
    this.returns = returnRig(world.cad.parts);
    this.named = named;
    this.entries = [];
    const click = world.cad.parts.find((p) => p.id === "click-assembly");
    const ratchet = world.cad.parts.find((p) => p.id === "ratchet-wheel");
    this.cycle = click && ratchet ? ratchetCycle(click, ratchet) : null;
    this.pieces = new Map();
    for (const [id, part] of Object.entries(bundle.meshes)) {
      for (const piece of part.submeshes ?? [part]) {
        const key = world.bench ? benchLayer(id, piece.role) : piece.step;
        if (key == null || (world.barrelOnly && key !== 44)) continue;
        if (!this.pieces.has(key)) this.pieces.set(key, []);
        this.pieces.get(key).push({ id, part, piece });
      }
    }
  }

  build(key, material) {
    const group = new T.Group();
    const set = this.pieces.get(key);
    if (!set) throw new Error(`Missing or duplicate CAD layer ${key}`);
    this.pieces.delete(key);
    const { bench, barrelOnly } = this.world;
    if (bench) {
      group.scale.setScalar(1 / bench.mmPerUnit);
      group.rotation.z = bench.angle;
      group.position.fromArray(bench.origin);
    } else {
      group.scale.setScalar(1 / 1.37);
      group.position.z = -1.48;
      if (barrelOnly)
        group.position.set(
          -set[0].part.pivotX / 1.37,
          -set[0].part.pivotY / 1.37,
          -0.96 / 1.37,
        );
    }
    for (const { id, part, piece } of set) {
      const { role } = piece;
      const geo = cadGeometry(piece, deforms(id, role));
      const finish = metal(id, piece);
      let head = 0;
      if ([17, 27, 28, 34].includes(finish.finish)) {
        geo.computeBoundingBox();
        head =
          piece.step < 25 || piece.step === 50
            ? -geo.boundingBox.min.z
            : geo.boundingBox.max.z;
      }
      if (finish.finish === 31) {
        head =
          this.world.cad.parts
            .find((p) => p.id === id)
            .datums.find((d) => d.name === "tooth-land")?.z ?? 0;
      }
      let rimRadius = 0;
      if (role === "rim") {
        const p = geo.attributes.position;
        for (let i = 0; i < p.count; i++)
          rimRadius = Math.max(
            rimRadius,
            Math.hypot(p.getX(i) - part.pivotX, p.getY(i) - part.pivotY),
          );
      }
      const turnCenter =
        finish.finish === 30
          ? this.world.cad.parts.find((p) => p.id === "balance-complete")
          : part;
      const mesh = new T.Mesh(
        geo,
        material({
          ...finish,
          head,
          rimRadius,
          stamp: imprint(id, geo, this.world.cad),
          centerX: turnCenter.pivotX,
          centerY: turnCenter.pivotY,
        }),
      );
      mesh.userData.cadId = id;
      mesh.userData.role = role;
      const origin = new T.Vector3(part.pivotX, part.pivotY, 0);
      const pivot = new T.Group();
      pivot.position.copy(origin);
      mesh.position.copy(origin).negate();
      pivot.add(mesh);
      group.add(pivot);
      if (["winding-stem", "crown-cap", "crown-gasket"].includes(id))
        pivot.name = "crown";
      if (id === "crown-cap" && piece.positions.length > 0)
        this.named.set("crown-cap", mesh);
      if (id === "click-assembly")
        this.blade = {
          mesh,
          origin,
          ...clickBlade(this.world.cad.parts, origin),
        };
      this.entries.push({ id, role, mesh, origin, pivot });
    }
    return group;
  }

  pose(frame) {
    const { motions } = frame.cad;
    const ratchetMotion = motions["ratchet-wheel"];
    for (const { id, role, mesh, origin, pivot } of this.entries) {
      if (id === "dial-feet") pivot.visible = frame.visibility?.dial !== false;
      if (role === "stud") continue;
      if (role === "hairspring") {
        flex(mesh, origin, motions[id].radians);
        continue;
      }
      if (deformPiece(mesh, origin, motions, this.returns, frame.springPack)) {
        // The eye follows the arbor.
        if (role === "mainspring") poseJoint(pivot, origin, ratchetMotion);
        continue;
      }
      const joint = motions[role] ?? motions[id];
      if (joint) poseJoint(pivot, origin, joint);
    }
    if (this.blade && this.cycle) {
      const { mesh, origin, angle, length } = this.blade;
      const lift = windingLift(this.cycle, ratchetMotion?.radians ?? 0);
      bendClick(mesh, lift, origin, angle, length);
    }
  }
}
