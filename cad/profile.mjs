const cross = ([x, y], [u, v], [a, b]) => (u - x) * (b - y) - (v - y) * (a - x);

export function contact(a, b) {
  let touch = false;
  for (let i = 0; i < a.length; i++) {
    const p = a[i],
      q = a[(i + 1) % a.length];
    const x0 = Math.min(p[0], q[0]) - 1e-8,
      x1 = Math.max(p[0], q[0]) + 1e-8;
    const y0 = Math.min(p[1], q[1]) - 1e-8,
      y1 = Math.max(p[1], q[1]) + 1e-8;
    for (let j = 0; j < b.length; j++) {
      const u = b[j],
        v = b[(j + 1) % b.length];
      if (
        Math.max(u[0], v[0]) < x0 ||
        Math.min(u[0], v[0]) > x1 ||
        Math.max(u[1], v[1]) < y0 ||
        Math.min(u[1], v[1]) > y1
      )
        continue;
      const side = cross(p, q, u) * cross(p, q, v),
        other = cross(u, v, p) * cross(u, v, q);
      if (side < -1e-11 && other < -1e-11) return "blocked";
      if (side <= 1e-11 && other <= 1e-11) touch = true;
    }
  }
  return touch ? "touch" : "clear";
}

export function closest([x, y], outline) {
  let gap = Infinity;
  for (let i = 0; i < outline.length; i++) {
    const [u, v] = outline[i],
      [s, t] = outline[(i + 1) % outline.length];
    const dx = s - u,
      dy = t - v;
    if (!dx && !dy) continue;
    const k = Math.max(
      0,
      Math.min(1, ((x - u) * dx + (y - v) * dy) / (dx * dx + dy * dy)),
    );
    gap = Math.min(gap, Math.hypot(x - u - k * dx, y - v - k * dy));
  }
  return gap;
}

export const nearest = (p, q) =>
  Math.min(...p.map((x) => closest(x, q)), ...q.map((x) => closest(x, p)));
