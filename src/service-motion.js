import { bladePoint, keeperAt } from "../cad/service.mjs";

// Always deform the seated mesh, including when the user scrubs backwards.
// A mesh nobody has moved yet already holds its resting phase.
export function deform(mesh, phase, move, resting) {
  if ((mesh.userData.phase ?? resting) === phase) return;
  const geometry = mesh.geometry;
  const p = geometry.attributes.position;
  const rest = (mesh.userData.rest ??= p.array.slice());
  for (let i = 0; i < p.count; ++i) {
    const j = 3 * i;
    p.setXYZ(i, ...move(rest[j], rest[j + 1], rest[j + 2]));
  }
  mesh.userData.phase = phase;
  p.needsUpdate = true;
  geometry.computeVertexNormals();
  geometry.computeBoundingSphere();
}

export function releaseKeeper(
  group,
  phase,
  origin = { x: 0, y: 0 },
  orientation = 0,
  direction = 1,
) {
  const service = keeperAt(phase);
  group.rotation.z = service.rotation;
  deform(group.children[0], phase, (x, y, z) => [
    x,
    y,
    z +
      direction *
        service.lift(Math.atan2(y - origin.y, x - origin.x) - orientation),
  ]);
}

export function bendClick(mesh, lift, origin, angle, length) {
  const c = Math.cos(angle),
    s = Math.sin(angle);
  deform(mesh, lift, (x, y, z) => {
    const u = x - origin.x,
      v = y - origin.y;
    const [dx, dy] = bladePoint(u * c + v * s, v * c - u * s, length, -lift);
    return [origin.x + dx * c - dy * s, origin.y + dx * s + dy * c, z];
  });
}
