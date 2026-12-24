const tau = 2 * Math.PI;

function radius(pack, n) {
  const last = pack.radii.length - 1;
  const t = Math.min(last, Math.max(0, (n * last) / pack.turns));
  const i = Math.min(last - 1, Math.floor(t));
  return pack.radii[i] + (t - i) * (pack.radii[i + 1] - pack.radii[i]);
}

// Identify the turn from the baked vertex once. The two edges of the
// ribbon and the punched eye must stay on the same material station.
function stations(p, origin, reference, phase) {
  const data = new Float32Array(p.count * 4);
  for (let i = 0; i < p.count; i++) {
    const x = p.getX(i) - origin.x,
      y = p.getY(i) - origin.y;
    const r = Math.hypot(x, y);
    const cycles = (Math.atan2(y, x) - phase) / tau;
    let n = 0,
      error = Infinity;
    for (
      let a = cycles - Math.floor(cycles) - 1;
      a <= reference.turns + 0.01;
      a++
    ) {
      if (a < -0.01) continue;
      const delta = Math.abs(radius(reference, a) - r);
      if (delta < error) {
        error = delta;
        n = a;
      }
    }
    const t = Math.min(1, Math.max(0, (n - 1) / (reference.turns - 2)));
    data[4 * i] = n;
    data[4 * i + 1] = t * t * (3 - 2 * t);
    data[4 * i + 2] = radius(reference, n);
    data[4 * i + 3] = r;
  }
  return data;
}

export function packRibbon(mesh, origin, pack) {
  if (!pack || mesh.userData.turnCount === pack.current.turns) return;
  const { reference, current, phase } = pack;
  const { position: p, normal } = mesh.geometry.attributes;
  const rest = (mesh.userData.rest ??= p.array.slice());
  const normals = (mesh.userData.restNormal ??= normal.array.slice());
  const turns = current.turns - reference.turns;
  mesh.userData.turnCount = current.turns;
  if (Math.abs(turns) < 1e-8) {
    p.array.set(rest);
    normal.array.set(normals);
  } else {
    if (!mesh.userData.stations) {
      p.array.set(rest);
      mesh.userData.stations = stations(p, origin, reference, phase);
    }
    const material = mesh.userData.stations;
    for (let i = 0; i < p.count; i++) {
      const j = 4 * i,
        k = 3 * i;
      // The first half-turn is captive. Interpolating different pack
      // samples here would let the punched eye creep on the arbor.
      if (material[j] < 0.5) continue;
      const travel = turns * material[j + 1];
      const delta = radius(current, material[j] + travel) - material[j + 2];
      const scale = 1 + delta / material[j + 3];
      const c = Math.cos(tau * travel),
        s = Math.sin(tau * travel);
      const x = rest[k] - origin.x,
        y = rest[k + 1] - origin.y;
      p.setXY(
        i,
        origin.x + scale * (c * x - s * y),
        origin.y + scale * (s * x + c * y),
      );
      normal.setXY(
        i,
        c * normals[k] - s * normals[k + 1],
        s * normals[k] + c * normals[k + 1],
      );
    }
  }
  p.needsUpdate = true;
  normal.needsUpdate = true;
}
