import assert from "node:assert/strict";
import { Matrix4, Raycaster, Vector3 } from "three";

// Catalogue page 4 defines interchangeability, not metric dimensions.
// Reference, service steps, head Ø, thread Ø, total length, minimum slot depth and blade width (mm).
const sizes = [
  ["012 736", [6, 6], 0.81, 0.46, 0.584, 0.041, 0.12555],
  ["012 354", [8, 10, 10, 20], 1.1, 0.45, 0.55, 0.063, 0.1705],
  ["012 424", [18, 47, 50], 1.12, 0.6, 0.84, 0.052, 0.1736],
  ["012 539", [26], 2.3, 0.76, 1.14, 0.178, 0.214],
  ["012 420", [28, 37, 37, 37], 1.44, 0.76, 2.47, 0.148, 0.22],
  ["012 123", [30], 0.588, 0.3, 0.805, 0.152, 0.1],
  ["012 066", [32, 32], 1.48, 0.7, 1.5, 0.14, 0.22],
  ["012 919", [35], 4.44, 0.58, 0.94, 0.209, 0.31],
];

// At half depth the blade bears on the parallel sides, below the bevel.
function checkCut(mesh, frame, slot, inward, width, depth, label) {
  const pose = frame
    .clone()
    .multiply(
      new Matrix4().makeRotationZ(slot.rz).setPosition(slot.x, slot.y, slot.z),
    );
  const point = new Vector3(0, 0, (inward * depth) / 2).applyMatrix4(pose);
  for (const sign of [-1, 1]) {
    const side = new Vector3(0, sign, 0).transformDirection(pose);
    const wall = new Raycaster(point, side).intersectObject(mesh, false)[0];
    assert.ok(
      wall && Math.abs(wall.distance - width / 2) < 0.0003,
      `Baked slot wall: ${label}`,
    );
  }
  const down = new Vector3(0, 0, inward).transformDirection(pose);
  const floor = new Raycaster(point, down).intersectObject(mesh, false)[0];
  assert.ok(
    floor && Math.abs(floor.distance - depth / 2) < 0.0003,
    `Baked slot floor: ${label}`,
  );
}

export function checkFasteners(assembly, meshes) {
  const found = [];
  function visit(s, step, ref, frame = new Matrix4()) {
    if (s.op === "transform")
      frame = frame
        .clone()
        .multiply(new Matrix4().makeRotationZ(s.rz).setPosition(s.x, s.y, s.z));
    if (s.op === "member") step = s.step;
    const spec = sizes.find(([, steps]) => steps.includes(step));
    if (spec && s.op === "cut") {
      const [name, , head, thread, length, depth, width] = spec;
      const label = `${name} at step ${step}`;
      assert.ok(ref.includes(name), label);
      const profile = s.base.profile;
      assert.ok(profile?.length > 12, `Incomplete screw body: ${label}`);
      const tip = profile[0][1],
        face = profile.at(-1)[1];
      const shank = profile.filter(
        ([, z]) => Math.abs(z - tip) < length * 0.55,
      );
      const diameter = (points) => 2 * Math.max(...points.map(([r]) => r));
      const near = (a, b) => Math.abs(a - b) < 1e-6;
      assert.ok(near(Math.abs(face - tip), length), `Length: ${label}`);
      assert.ok(near(diameter(profile), head), `Head diameter: ${label}`);
      assert.ok(near(diameter(shank), thread), `Thread diameter: ${label}`);
      assert.ok(
        shank.filter(([r]) => near(2 * r, thread)).length >= 4,
        `Missing thread crests: ${label}`,
      );
      assert.equal(s.tools.length, step === 26 ? 3 : 1, `Slot count: ${label}`);
      let previous;
      for (const tool of s.tools) {
        const slot = tool.op === "along-x" ? tool.solid : tool;
        assert.equal(slot.solid.op, "along-x", label);
        // The cross-section is revolved a quarter turn about Y; local X becomes -Z.
        const section = slot.solid.solid.outline;
        const offsets = section.map(
          ([x]) => (slot.z - x - face) * Math.sign(tip - face),
        );
        const floor = Math.max(...offsets);
        assert.ok(
          Math.min(...offsets) < 0 && floor > 0,
          `Closed slot: ${label}`,
        );
        assert.ok(
          floor >= depth - 1e-6 && floor < length / 2,
          `Slot depth: ${label}`,
        );
        const walls = section.filter((_, i) => offsets[i] > 1e-6);
        assert.ok(
          walls.length === 4 &&
            walls.every(([, y]) => near(Math.abs(y) * 2, width)),
          `Blade fit: ${label}`,
        );
        const mouth = 2 * Math.max(...section.map(([, y]) => Math.abs(y)));
        assert.ok(
          mouth > width && mouth <= 1.2 * width,
          `Slot edge break: ${label}`,
        );
        if (previous) {
          const pitch = Math.hypot(slot.x - previous.x, slot.y - previous.y);
          assert.ok(
            near(slot.rz, previous.rz) && pitch - mouth >= 0.2,
            `Narrow land between slots: ${label}`,
          );
        }
        const axis =
          tool.op === "along-x"
            ? frame
                .clone()
                .multiply(
                  new Matrix4()
                    .makeRotationY(Math.PI / 2)
                    .setPosition(0, 0, tool.z),
                )
            : frame;
        checkCut(
          meshes.get(step),
          axis,
          slot,
          Math.sign(tip - face),
          width,
          floor,
          label,
        );
        previous = slot;
      }
      found.push(step);
      return;
    }
    if (s.solid) visit(s.solid, step, ref, frame);
    for (const child of s.items ?? []) visit(child, step, ref, frame);
  }
  for (const part of assembly.parts)
    visit(part.solid, part.catalogueStep, part.reference);
  assert.deepEqual(found.sort(), sizes.flatMap(([, steps]) => steps).sort());
  return found.length;
}
