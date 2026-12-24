import { readFileSync } from "node:fs";
import assert from "node:assert/strict";
import { CubicBezierCurve, LineCurve, Vector2 } from "three";
import { engravingFor } from "../src/marks.js";

// Our outlined inscriptions contain only absolute moves, lines and cubics.
// Coordinates already correspond to CAD millimetres before the SVG Y flip.
function* strokes(svg) {
  const path = svg.match(/transform="scale\(1,-1\)" d="([^"]+)"/)?.[1];
  assert.ok(path && !/[^MLCZ\s\d.\-]/.test(path), "Unsupported engraving path");
  const tokens = path.match(/[MLCZ]|-?\d*\.?\d+/g);
  let i = 0,
    op,
    start,
    last;
  const point = () => new Vector2(Number(tokens[i++]), Number(tokens[i++]));
  while (i < tokens.length) {
    if (/^[MLCZ]$/.test(tokens[i])) op = tokens[i++];
    if (op === "M") {
      last = start = point();
      op = "L";
      continue;
    }
    const edge =
      op === "C"
        ? new CubicBezierCurve(last, point(), point(), point())
        : new LineCurve(last, op === "Z" ? start : point());
    yield* edge.getPoints(Math.max(1, Math.ceil(edge.getLength() / 0.025)));
    last = edge.getPoint(1);
  }
}

// Test against the upward faces, including anything covering the print land.
function surface(mesh, z) {
  const faces = [];
  for (const { positions: p, indices } of mesh.submeshes ?? [mesh]) {
    for (let i = 0; i < indices.length; i += 3) {
      const a = indices[i] * 3,
        b = indices[i + 1] * 3,
        c = indices[i + 2] * 3;
      if (Math.max(p[a + 2], p[b + 2], p[c + 2]) < z - 0.0001) continue;
      const x = p[a],
        y = p[a + 1],
        dx = p[b] - x,
        dy = p[b + 1] - y,
        ex = p[c] - x,
        ey = p[c + 1] - y;
      const area = dx * ey - dy * ex;
      if (area <= 1e-12) continue;
      const land = [a, b, c].every((k) => Math.abs(p[k + 2] - z) < 0.0001);
      faces.push({ x, y, dx, dy, ex, ey, area, land });
    }
  }
  return (point) => {
    let covered = false;
    for (const f of faces) {
      const x = point.x - f.x,
        y = point.y - f.y;
      const u = x * f.ey - y * f.ex,
        v = f.dx * y - f.dy * x;
      if (u < -1e-9 || v < -1e-9 || u + v > f.area + 1e-9) continue;
      if (!f.land) return false;
      covered = true;
    }
    return covered;
  };
}

export function checkEngraving(assembly, bundle) {
  for (const part of assembly.parts) {
    const mark = engravingFor(part.id, assembly);
    if (!mark) continue;
    const onFace = surface(bundle.meshes[part.id], mark.z);
    const points = [...strokes(readFileSync(mark.url, "utf8"))];
    const off = points.filter((p) => !onFace(p));
    assert.ok(
      points.length > 0 && !off.length,
      `${part.id}: ${off.length}/${points.length} engraving samples clipped, first at ${off[0]?.toArray()}`,
    );
  }
}
