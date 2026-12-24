// Area-weighted vertex normals, as Three.js computes them. OCC emits separate
// vertices for adjacent faces, so coincident vertices whose normals are within
// about 30° are then blended. Flat lands, slots and sharp shoulders stay crisp.
// Everything is accumulated in Float32 to match the previous BufferAttribute path.
export function smoothNormals(positions, indices) {
  const count = positions.length / 3;
  const normals = new Float32Array(positions.length);
  for (let t = 0; t < indices.length; t += 3) {
    const a = 3 * indices[t],
      b = 3 * indices[t + 1],
      c = 3 * indices[t + 2];
    const bx = positions[b],
      by = positions[b + 1],
      bz = positions[b + 2];
    const cbx = positions[c] - bx,
      cby = positions[c + 1] - by,
      cbz = positions[c + 2] - bz;
    const abx = positions[a] - bx,
      aby = positions[a + 1] - by,
      abz = positions[a + 2] - bz;
    const nx = cby * abz - cbz * aby,
      ny = cbz * abx - cbx * abz,
      nz = cbx * aby - cby * abx;
    normals[a] += nx;
    normals[a + 1] += ny;
    normals[a + 2] += nz;
    normals[b] += nx;
    normals[b + 1] += ny;
    normals[b + 2] += nz;
    normals[c] += nx;
    normals[c + 1] += ny;
    normals[c + 2] += nz;
  }
  for (let i = 0; i < normals.length; i += 3) {
    const s =
      1 /
      (Math.sqrt(
        normals[i] * normals[i] +
          normals[i + 1] * normals[i + 1] +
          normals[i + 2] * normals[i + 2],
      ) || 1);
    normals[i] *= s;
    normals[i + 1] *= s;
    normals[i + 2] *= s;
  }

  // Open-addressed table from position to the first group at that position.
  // Groups sharing a position are chained in creation order.
  let size = 1;
  while (size < 2 * count) size <<= 1;
  const mask = size - 1;
  const table = new Int32Array(size).fill(-1);
  const first = new Int32Array(count);
  const next = new Int32Array(count);
  const members = new Int32Array(count);
  const sums = new Float64Array(3 * count);
  const owner = new Int32Array(count).fill(-1);
  const word = new Float32Array(1);
  const bits = new Int32Array(word.buffer);
  const hash = (x) => {
    word[0] = x + 0; // -0 and 0 share a key, as their strings did.
    return bits[0];
  };
  let groups = 0;
  for (let i = 0; i < count; i++) {
    const j = 3 * i;
    if (Math.abs(normals[j + 2]) > 0.999) continue;
    const x = positions[j],
      y = positions[j + 1],
      z = positions[j + 2];
    let slot =
      (Math.imul(hash(x), 73856093) ^
        Math.imul(hash(y), 19349663) ^
        Math.imul(hash(z), 83492791)) &
      mask;
    for (;;) {
      const head = table[slot];
      if (head < 0) break;
      const k = 3 * first[head];
      if (
        positions[k] === x &&
        positions[k + 1] === y &&
        positions[k + 2] === z
      )
        break;
      slot = (slot + 1) & mask;
    }
    let group = table[slot],
      last = -1;
    while (group >= 0) {
      const k = 3 * first[group];
      if (
        normals[k] * normals[j] +
          normals[k + 1] * normals[j + 1] +
          normals[k + 2] * normals[j + 2] >
        0.87
      )
        break;
      last = group;
      group = next[group];
    }
    if (group < 0) {
      group = groups++;
      first[group] = i;
      next[group] = -1;
      if (last < 0) table[slot] = group;
      else next[last] = group;
    }
    sums[3 * group] += normals[j];
    sums[3 * group + 1] += normals[j + 1];
    sums[3 * group + 2] += normals[j + 2];
    members[group]++;
    owner[i] = group;
  }
  for (let g = 0; g < groups; g++) {
    if (members[g] < 2) continue;
    const x = sums[3 * g],
      y = sums[3 * g + 1],
      z = sums[3 * g + 2];
    const s = 1 / (Math.sqrt(x * x + y * y + z * z) || 1);
    sums[3 * g] *= s;
    sums[3 * g + 1] *= s;
    sums[3 * g + 2] *= s;
  }
  for (let i = 0; i < count; i++) {
    const g = owner[i];
    if (g < 0 || members[g] < 2) continue;
    normals[3 * i] = sums[3 * g];
    normals[3 * i + 1] = sums[3 * g + 1];
    normals[3 * i + 2] = sums[3 * g + 2];
  }
  return normals;
}
