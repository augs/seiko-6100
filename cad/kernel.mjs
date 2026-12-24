import { requiredDrives, driveChecks, moveSolid } from "./drive.mjs";
import { checkKeeper } from "./diashock.mjs";
import { clickCheck, indexCheck } from "./contacts.mjs";

export const requiredPoses = [
  "entry-lock",
  "entry-unlock",
  "entry-impulse-stone",
  "entry-impulse-club",
  "entry-drop",
  "exit-lock",
  "exit-impulse",
  "exit-drop",
  "rotor-360",
  "train-pitch",
  "magic-lever-crank",
  "calendar-rollover",
  "motion-calendar-mesh",
  "click-unwind-lock",
  "collet-seat",
  "upper-diashock",
  "lower-diashock",
  "index-day",
  "index-date",
  ...requiredDrives.map((id) => "drive-" + id),
];

function cleanLoop(points) {
  const clean = [];
  for (const p of points) {
    if (
      !clean.length ||
      Math.hypot(
        p[0] - clean[clean.length - 1][0],
        p[1] - clean[clean.length - 1][1],
      ) > 1e-6
    ) {
      clean.push(p);
    }
  }
  if (
    clean.length > 1 &&
    Math.hypot(
      clean[0][0] - clean[clean.length - 1][0],
      clean[0][1] - clean[clean.length - 1][1],
    ) < 1e-6
  ) {
    clean.pop();
  }
  return clean;
}

function signedArea(pts) {
  let s = 0;
  for (let i = 0; i < pts.length; i++) {
    const a = pts[i],
      b = pts[(i + 1) % pts.length];
    s += a[0] * b[1] - b[0] * a[1];
  }
  return s / 2;
}

function makeWire2D(oc, points, z) {
  const clean = cleanLoop(points);
  const mk = new oc.BRepBuilderAPI_MakeWire();
  for (let i = 0; i < clean.length; i++) {
    const a = clean[i],
      b = clean[(i + 1) % clean.length];
    const edge = new oc.BRepBuilderAPI_MakeEdge(
      new oc.gp_Pnt(a[0], a[1], z),
      new oc.gp_Pnt(b[0], b[1], z),
    );
    mk.Add(edge.Edge());
  }
  return mk.Wire();
}

// Each long edge is one interpolated, C2-continuous OCC curve. Join the
// ends across the thickness, not once per turn or at the bridle.
function makeRibbon(oc, spec) {
  const wire = new oc.BRepBuilderAPI_MakeWire();
  const point = ([x, y]) => new oc.gp_Pnt(x, y, spec.zMin);
  const spline = (points) => {
    const array = new oc.NCollection_Array1_gp_Pnt(1, points.length);
    points.forEach((p, i) => array.SetValue(i + 1, point(p)));
    const curve = new oc.GeomAPI_Interpolate(
      new oc.NCollection_HArray1_gp_Pnt(array),
      false,
      1e-7,
    );
    curve.Perform();
    if (!curve.IsDone())
      throw new Error("Unable to interpolate mainspring edge");
    const edge = curve.Curve();
    // Bounded spans keep the mesher's curvature estimates local without
    // interrupting continuity: every span belongs to the same spline.
    const start = edge.FirstParameter(),
      end = edge.LastParameter();
    const spans = Math.ceil(points.length / 6);
    for (let i = 0; i < spans; i++) {
      wire.Add(
        new oc.BRepBuilderAPI_MakeEdge(
          edge,
          start + ((end - start) * i) / spans,
          start + ((end - start) * (i + 1)) / spans,
        ).Edge(),
      );
    }
  };
  const end = (a, b) =>
    wire.Add(new oc.BRepBuilderAPI_MakeEdge(point(a), point(b)).Edge());
  spline(spec.outer);
  end(spec.outer.at(-1), spec.inner.at(-1));
  spline([...spec.inner].reverse());
  end(spec.inner[0], spec.outer[0]);
  const face = new oc.BRepBuilderAPI_MakeFace(wire.Wire(), true).Face();
  return new oc.BRepPrimAPI_MakePrism(
    face,
    new oc.gp_Vec(0, 0, spec.height),
    false,
    true,
  ).Shape();
}

// Content signatures let the bake reuse measurements across runs. A shape
// is signed by the spec it was built from and the moves applied since.
let memo = null;
const signatures = new WeakMap();

export function derive(shape, base, ...params) {
  const parent = memo && shape !== base && signatures.get(base);
  if (parent) signatures.set(shape, memo.hash([parent, ...params]));
  return shape;
}

function buildSigned(oc, spec) {
  const shape = buildSolid(oc, spec);
  if (memo) signatures.set(shape, memo.hash(["spec", spec]));
  return shape;
}

export function buildSolid(oc, spec) {
  switch (spec.op) {
    case "ribbon":
      return makeRibbon(oc, spec);
    case "prism": {
      const outerRaw = cleanLoop(spec.outline);
      const outer =
        signedArea(outerRaw) < 0 ? [...outerRaw].reverse() : outerRaw;
      const faceMaker = new oc.BRepBuilderAPI_MakeFace(
        makeWire2D(oc, outer, spec.zMin),
        true,
      );
      for (const h of spec.holes || []) {
        const innerRaw = cleanLoop(h);
        if (innerRaw.length < 3) continue;
        const inner =
          signedArea(innerRaw) > 0 ? [...innerRaw].reverse() : innerRaw;
        faceMaker.Add(makeWire2D(oc, inner, spec.zMin));
      }
      const fixer = new oc.ShapeFix_Face(faceMaker.Face());
      fixer.Perform();
      return new oc.BRepPrimAPI_MakePrism(
        fixer.Face(),
        new oc.gp_Vec(0, 0, spec.height),
        false,
        true,
      ).Shape();
    }

    case "cylinder": {
      const ax = new oc.gp_Ax2(
        new oc.gp_Pnt(spec.x, spec.y, spec.zMin),
        new oc.gp_Dir(0, 0, 1),
      );
      const outer = new oc.BRepPrimAPI_MakeCylinder(
        ax,
        spec.radius,
        spec.height,
      ).Shape();
      if (spec.bore > 1e-5) {
        const innerAx = new oc.gp_Ax2(
          new oc.gp_Pnt(spec.x, spec.y, spec.zMin - 0.1),
          new oc.gp_Dir(0, 0, 1),
        );
        const inner = new oc.BRepPrimAPI_MakeCylinder(
          innerAx,
          spec.bore,
          spec.height + 0.2,
        ).Shape();
        return new oc.BRepAlgoAPI_Cut(outer, inner).Shape();
      }
      return outer;
    }

    case "along-x": {
      const transform = new oc.gp_Trsf();
      transform.SetRotation(
        new oc.gp_Ax1(new oc.gp_Pnt(0, 0, 0), new oc.gp_Dir(0, 1, 0)),
        Math.PI / 2,
      );
      transform.SetTranslationPart(new oc.gp_Vec(0, 0, spec.z));
      return new oc.BRepBuilderAPI_Transform(
        buildSolid(oc, spec.solid),
        transform,
        true,
      ).Shape();
    }
    case "revolve": {
      const clean = cleanLoop(spec.profile);
      const alongX = spec.axis === "x";
      const point = ([r, distance]) =>
        alongX
          ? new oc.gp_Pnt(spec.x + distance, spec.y + r, spec.z)
          : new oc.gp_Pnt(spec.x + r, spec.y, spec.z + distance);
      const mk = new oc.BRepBuilderAPI_MakeWire();
      for (let i = 0; i < clean.length; i++) {
        const a = clean[i],
          b = clean[(i + 1) % clean.length];
        const edge = new oc.BRepBuilderAPI_MakeEdge(point(a), point(b));
        mk.Add(edge.Edge());
      }
      const face = new oc.BRepBuilderAPI_MakeFace(mk.Wire(), true).Face();
      const fixer = new oc.ShapeFix_Face(face);
      fixer.Perform();
      const axis = new oc.gp_Ax1(
        new oc.gp_Pnt(spec.x, spec.y, spec.z),
        alongX ? new oc.gp_Dir(1, 0, 0) : new oc.gp_Dir(0, 0, 1),
      );
      return new oc.BRepPrimAPI_MakeRevol(fixer.Face(), axis).Shape();
    }

    case "fuse": {
      const built = spec.items.map((item) => buildSolid(oc, item));
      if (built.length === 1) return built[0];
      // Compound keeps disjoint/touching sub-solids fast & exact while preserving solid validity
      const comp = new oc.TopoDS_Compound();
      const builder = new oc.TopoDS_Builder();
      builder.MakeCompound(comp);
      for (const s of built) builder.Add(comp, s);
      return comp;
    }

    case "cut": {
      let acc;
      if (spec.base.op === "fuse") {
        const items = spec.base.items.map((item) => buildSolid(oc, item));
        acc = items[0];
        for (let i = 1; i < items.length; i++) {
          acc = new oc.BRepAlgoAPI_Fuse(acc, items[i]).Shape();
        }
      } else {
        acc = buildSolid(oc, spec.base);
      }
      for (const tool of spec.tools) {
        acc = new oc.BRepAlgoAPI_Cut(acc, buildSolid(oc, tool)).Shape();
      }
      return acc;
    }

    case "transform": {
      return new oc.BRepBuilderAPI_Transform(
        buildSolid(oc, spec.solid),
        makeTransform(oc, spec),
        true,
      ).Shape();
    }

    case "member":
    case "paint":
      return buildSolid(oc, spec.solid);

    default:
      throw new Error(`Unknown solid op: ${spec.op}`);
  }
}

function hasPaint(spec) {
  if (!spec || typeof spec !== "object") return false;
  if (spec.op === "paint" || spec.op === "member") return true;
  if (spec.op === "fuse") return spec.items.some(hasPaint);
  if (spec.op === "transform") return hasPaint(spec.solid);
  return false;
}

function makeTransform(oc, spec) {
  const trsf = new oc.gp_Trsf();
  if (Math.abs(spec.rz) > 1e-12) {
    const rot = new oc.gp_Trsf();
    rot.SetRotation(
      new oc.gp_Ax1(new oc.gp_Pnt(0, 0, 0), new oc.gp_Dir(0, 0, 1)),
      spec.rz,
    );
    trsf.Multiply(rot);
  }
  if (
    Math.abs(spec.x) > 1e-12 ||
    Math.abs(spec.y) > 1e-12 ||
    Math.abs(spec.z) > 1e-12
  ) {
    const trans = new oc.gp_Trsf();
    trans.SetTranslation(new oc.gp_Vec(spec.x, spec.y, spec.z));
    trans.Multiply(trsf);
    return trans;
  }
  return trsf;
}

function collectPaintedShapes(oc, spec, color, out, step, role = "") {
  if (spec.op === "member") {
    collectPaintedShapes(oc, spec.solid, color, out, spec.step, spec.role);
  } else if (spec.op === "paint") {
    collectPaintedShapes(oc, spec.solid, spec.color, out, step, role);
  } else if (spec.op === "fuse") {
    for (const item of spec.items)
      collectPaintedShapes(oc, item, color, out, step, role);
  } else if (spec.op === "transform" && hasPaint(spec.solid)) {
    const inner = [];
    collectPaintedShapes(oc, spec.solid, color, inner, step, role);
    const trsf = makeTransform(oc, spec);
    for (const entry of inner) {
      out.push({
        ...entry,
        shape: new oc.BRepBuilderAPI_Transform(entry.shape, trsf, true).Shape(),
      });
    }
  } else {
    out.push({ color, step, role, shape: buildSolid(oc, spec) });
  }
}

export function rotateShapeAroundZ(oc, shape, px, py, angleRad) {
  if (Math.abs(angleRad) < 1e-12) return shape;
  const trsf = new oc.gp_Trsf();
  trsf.SetRotation(
    new oc.gp_Ax1(new oc.gp_Pnt(px, py, 0), new oc.gp_Dir(0, 0, 1)),
    angleRad,
  );
  return derive(
    new oc.BRepBuilderAPI_Transform(shape, trsf, false).Shape(),
    shape,
    "rz",
    px,
    py,
    angleRad,
  );
}

export function measureVolume(oc, shape) {
  const props = new oc.GProp_GProps();
  oc.BRepGProp.VolumeProperties(shape, props);
  return Math.max(0, props.Mass());
}

export function boundingBox(oc, shape) {
  const box = new oc.Bnd_Box();
  oc.BRepBndLib.Add(shape, box, false);
  if (box.IsVoid()) {
    return {
      xMin: 0,
      yMin: 0,
      zMin: 0,
      xMax: 0,
      yMax: 0,
      zMax: 0,
      empty: true,
    };
  }
  const cMin = box.CornerMin();
  const cMax = box.CornerMax();
  return {
    xMin: cMin.X(),
    yMin: cMin.Y(),
    zMin: cMin.Z(),
    xMax: cMax.X(),
    yMax: cMax.Y(),
    zMax: cMax.Z(),
    empty: false,
  };
}

function tessellateShape(oc, shape, linDefl = 0.006, angDefl = 0.14) {
  new oc.BRepMesh_IncrementalMesh(shape, linDefl, false, angDefl, false);
  const exp = new oc.TopExp_Explorer(shape, oc.TopAbs_ShapeEnum.TopAbs_FACE);
  const positions = [];
  const indices = [];
  let vertexOffset = 0;
  let faceCount = 0;

  while (exp.More()) {
    const face = oc.TopoDS.Face(exp.Current());
    faceCount++;
    const loc = new oc.TopLoc_Location();
    const tri = oc.BRep_Tool.Triangulation(face, loc, 0);
    if (tri) {
      const nbNodes = tri.NbNodes();
      const nbTris = tri.NbTriangles();
      const trsf = loc.Transformation();
      const reversed =
        face.Orientation() === oc.TopAbs_Orientation.TopAbs_REVERSED;
      for (let i = 1; i <= nbNodes; i++) {
        const pt = tri.Node(i).Transformed(trsf);
        positions.push(pt.X(), pt.Y(), pt.Z());
      }
      for (let i = 1; i <= nbTris; i++) {
        const t = tri.Triangle(i);
        const i1 = t.Value(1) - 1 + vertexOffset;
        const i2 = t.Value(2) - 1 + vertexOffset;
        const i3 = t.Value(3) - 1 + vertexOffset;
        if (reversed) indices.push(i1, i3, i2);
        else indices.push(i1, i2, i3);
      }
      vertexOffset += nbNodes;
    }
    exp.Next();
  }

  return {
    positions: new Float32Array(positions),
    indices: new Uint32Array(indices),
    faceCount,
  };
}

function aabbDistance(a, b) {
  if (!a || !b || a.empty || b.empty) return 0;
  const dx = Math.max(0, a.xMin - b.xMax, b.xMin - a.xMax);
  const dy = Math.max(0, a.yMin - b.yMax, b.yMin - a.yMax);
  const dz = Math.max(0, a.zMin - b.zMax, b.zMin - a.zMax);
  return Math.hypot(dx, dy, dz);
}

function measurePair(oc, shapeA, shapeB, needMesh) {
  const a = memo && signatures.get(shapeA);
  const b = memo && signatures.get(shapeB);
  const key = a && b && memo.hash(["pair", a, b]);
  const known = key && memo.pairs.get(key);
  if (known && !(needMesh && known.overlapVolumeMm3 > 1e-6))
    return { ...known, mesh: null };
  const m = measureShapes(oc, shapeA, shapeB, needMesh);
  if (key)
    memo.pairs.set(key, {
      minDistanceMm: m.minDistanceMm,
      overlapVolumeMm3: m.overlapVolumeMm3,
      overlapDepthMm: m.overlapDepthMm,
    });
  return m;
}

function measureShapes(oc, shapeA, shapeB, needMesh) {
  const distTool = new oc.BRepExtrema_DistShapeShape(shapeA, shapeB);
  const done = distTool.IsDone();
  const minDistanceMm = done ? distTool.Value() : NaN;
  distTool.delete();
  // An unmeasured gap is not a large clearance.
  if (!done) throw new Error("Open CASCADE could not measure a clearance");
  let overlapVolumeMm3 = 0;
  let overlapDepthMm = 0;
  let mesh = null;

  if (minDistanceMm < 0.002) {
    const common = new oc.BRepAlgoAPI_Common(shapeA, shapeB);
    const commonShape = common.Shape();
    common.delete();
    overlapVolumeMm3 = measureVolume(oc, commonShape);
    if (overlapVolumeMm3 > 1e-6) {
      const bb = boundingBox(oc, commonShape);
      if (!bb.empty) {
        overlapDepthMm = Math.min(
          bb.xMax - bb.xMin,
          bb.yMax - bb.yMin,
          bb.zMax - bb.zMin,
        );
      }
      if (needMesh) {
        mesh = tessellateShape(oc, commonShape, 0.02, 0.35);
      }
    }
  }

  return { minDistanceMm, overlapVolumeMm3, overlapDepthMm, mesh };
}

function evaluateRule(rule, m) {
  const volTol = 1e-5; // 0.00001 mm³ numeric boolean tolerance
  switch (rule.kind.type) {
    case "running-clearance":
      if (m.overlapVolumeMm3 > volTol) return "fail";
      if (
        m.minDistanceMm >= rule.kind.minMm * 0.75 &&
        m.minDistanceMm <= rule.kind.maxMm * 1.15
      )
        return "pass";
      return "fail";
    case "fixed-joint":
      if (m.overlapVolumeMm3 > volTol) return "fail";
      if (m.minDistanceMm <= 0.03) return "pass";
      return "fail";
    case "sliding-contact":
      if (m.overlapVolumeMm3 > 1e-4) return "fail";
      return "pass";
    case "intermittent-contact":
      if (m.overlapVolumeMm3 > 1e-4) return "fail";
      return "pass";
    case "must-not-touch":
      if (m.overlapVolumeMm3 > volTol) return "fail";
      return m.minDistanceMm >= rule.kind.minClearanceMm ? "pass" : "fail";
    default:
      return m.overlapVolumeMm3 > volTol ? "fail" : "pass";
  }
}

// Escapement poses state which interfaces carry load. A pose fails on
// collision, on a lost contact it needs, or on a contact it must not have.
export function escapementStatus(pose, ef, fb) {
  const volLimit = 5e-4;
  if (ef.overlapVolumeMm3 > volLimit || fb.overlapVolumeMm3 > volLimit)
    return {
      status: "fail",
      note: `Solid interference detected (${(ef.overlapVolumeMm3 + fb.overlapVolumeMm3).toFixed(5)} mm³)`,
    };
  if (
    pose.expectEscapeForkContact
      ? ef.minDistanceMm >= 0.08
      : ef.minDistanceMm <= 0.005
  )
    return {
      status: "fail",
      note: pose.expectEscapeForkContact
        ? `Lost tooth-pallet contact (gap ${ef.minDistanceMm.toFixed(4)} mm)`
        : `Tooth did not clear stone during drop (gap ${ef.minDistanceMm.toFixed(4)} mm)`,
    };
  if (
    pose.expectForkBalanceContact
      ? fb.minDistanceMm >= 0.02
      : fb.minDistanceMm <= 0.005
  )
    return {
      status: "fail",
      note: pose.expectForkBalanceContact
        ? `Roller pin left the fork during impulse (gap ${fb.minDistanceMm.toFixed(4)} mm)`
        : `Roller pin did not clear the fork (gap ${fb.minDistanceMm.toFixed(4)} mm)`,
    };
  return {
    status: "pass",
    note: pose.expectEscapeForkContact
      ? `Tooth-pallet gap ${(ef.minDistanceMm * 1000).toFixed(1)} µm, zero penetration`
      : `Free drop clearance ${(ef.minDistanceMm * 1000).toFixed(1)} µm`,
  };
}

export function exportStep(oc, shapes) {
  const comp = new oc.TopoDS_Compound();
  const builder = new oc.TopoDS_Builder();
  builder.MakeCompound(comp);
  for (const s of shapes) builder.Add(comp, s);
  const writer = new oc.STEPControl_Writer();
  writer.Transfer(comp, oc.STEPControl_StepModelType.STEPControl_AsIs);
  const path = "/seiko-7009a-caliber.step";
  writer.Write(path);
  return oc.FS.readFile(path, { encoding: "utf8" });
}

// Inspect the finished faces: overlapping cuts can merge otherwise valid punches.
function guardOpenings(oc, shape) {
  const { TopAbs_FACE, TopAbs_WIRE, TopAbs_EDGE } = oc.TopAbs_ShapeEnum;
  const broadFaces = [];
  for (
    const faces = new oc.TopExp_Explorer(shape, TopAbs_FACE);
    faces.More();
    faces.Next()
  ) {
    let loops = 0,
      round = 0;
    for (
      const wires = new oc.TopExp_Explorer(faces.Current(), TopAbs_WIRE);
      wires.More();
      wires.Next()
    ) {
      loops++;
      const edges = new oc.TopExp_Explorer(wires.Current(), TopAbs_EDGE);
      const first = edges.Current();
      edges.Next();
      if (!edges.More()) {
        const curve = new oc.BRepAdaptor_Curve(oc.TopoDS.Edge(first));
        if (curve.GetType() === oc.GeomAbs_CurveType.GeomAbs_Circle) round++;
      }
    }
    if (loops > 1) broadFaces.push({ round, other: loops - round - 1 });
  }
  return broadFaces;
}

function typedMesh(m) {
  const typed = (g) => ({
    ...g,
    positions: Float32Array.from(g.positions),
    indices: Uint32Array.from(g.indices),
  });
  return m.submeshes ? { ...m, submeshes: m.submeshes.map(typed) } : typed(m);
}

function packedMesh(m) {
  return {
    positions: Array.from(m.positions),
    indices: Array.from(m.indices),
    faceCount: m.faceCount,
  };
}

// Everything level 1 learns about one part, so an unchanged part can be
// replayed from the bake cache without rebuilding its B-Rep.
function inspectPart(oc, part, shape, tessellate, envelope, keepout) {
  let valid = new oc.BRepCheck_Analyzer(shape).IsValid();
  let guardFaces;
  if (part.id === "date-dial-guard") {
    guardFaces = guardOpenings(oc, shape);
    valid =
      valid &&
      guardFaces.length === 2 &&
      guardFaces.every((face) => face.round === 13 && face.other === 1);
  }
  const volumeMm3 = measureVolume(oc, shape);
  const bb = boundingBox(oc, shape);
  const outside = envelope
    ? measurePair(oc, shape, envelope, false).minDistanceMm
    : undefined;
  const keepoutClear = keepout
    ? measureVolume(oc, new oc.BRepAlgoAPI_Common(shape, keepout).Shape()) <
      1e-8
    : undefined;
  let faceCount = 0;
  let mesh;
  if (tessellate) {
    if (hasPaint(part.solid)) {
      const painted = [];
      collectPaintedShapes(
        oc,
        part.solid,
        part.color,
        painted,
        part.catalogueStep,
      );
      // A shared finish doesn't imply the same service step or moving body.
      const groups = new Map();
      for (const { step, role, color, shape: member } of painted) {
        const key = JSON.stringify([step, role, color]);
        if (!groups.has(key))
          groups.set(key, { step, role, color, shapes: [] });
        groups.get(key).shapes.push(member);
      }
      const submeshes = [];
      for (const { step, role, color, shapes: shps } of groups.values()) {
        const allPos = [];
        const allIdx = [];
        let vOff = 0;
        for (const s of shps) {
          const m =
            role === "mainspring"
              ? tessellateShape(oc, s, 0.018, 0.25)
              : tessellateShape(oc, s);
          faceCount += m.faceCount;
          for (let i = 0; i < m.positions.length; i++)
            allPos.push(m.positions[i]);
          for (let i = 0; i < m.indices.length; i++)
            allIdx.push(m.indices[i] + vOff);
          vOff += m.positions.length / 3;
        }
        submeshes.push({
          color,
          step,
          role,
          positions: allPos,
          indices: allIdx,
        });
      }
      mesh = {
        submeshes,
        color: part.color,
        pivotX: part.pivotX,
        pivotY: part.pivotY,
      };
    } else {
      const m = packedMesh(tessellateShape(oc, shape));
      faceCount = m.faceCount;
      mesh = {
        step: part.catalogueStep,
        positions: m.positions,
        indices: m.indices,
        color: part.color,
        pivotX: part.pivotX,
        pivotY: part.pivotY,
      };
    }
  } else {
    const exp = new oc.TopExp_Explorer(shape, oc.TopAbs_ShapeEnum.TopAbs_FACE);
    while (exp.More()) {
      faceCount++;
      exp.Next();
    }
  }
  return {
    valid,
    guardFaces,
    volumeMm3,
    bb,
    outside,
    keepoutClear,
    faceCount,
    mesh,
  };
}

// The 4.90 mm factory height applies inside the 27.4 mm movement, not to case fittings.
const caseFittings = new Set(["crown-cap", "crown-gasket"]);
const projections = new Map([
  ["hour-wheel", [0.75, 0.76, 0.78]],
  ["cannon-pinion", [0.45, 1.05, 1.07]],
  ["fourth-wheel", [0.095, 1.27, 1.29]],
]);

export function createInspector(oc, assembly, options = {}) {
  const { tessellate = true } = options;
  const partMeta = new Map(assembly.parts.map((p) => [p.id, p]));
  // Solids are built on first use; a replayed part may never need one.
  const built = new Map();
  const shapeById = {
    has: (id) => partMeta.has(id),
    get: (id) => {
      if (!partMeta.has(id)) return undefined;
      if (!built.has(id)) {
        const spec = partMeta.get(id).solid;
        const shape = options.loadShape?.(id) ?? buildSolid(oc, spec);
        if (memo) signatures.set(shape, specSignature(id));
        built.set(id, shape);
      }
      return built.get(id);
    },
    values: () => assembly.parts.map((p) => shapeById.get(p.id)),
  };
  // A remembered fit needs only the two specs, not their solids.
  const specSignatures = new Map();
  const specSignature = (id) => {
    if (!specSignatures.has(id))
      specSignatures.set(id, memo.hash(["spec", partMeta.get(id).solid]));
    return specSignatures.get(id);
  };
  const measureParts = (a, b, needMesh) => {
    const known =
      memo &&
      memo.pairs.get(memo.hash(["pair", specSignature(a), specSignature(b)]));
    if (known && !(needMesh && known.overlapVolumeMm3 > 1e-6))
      return { ...known, mesh: null };
    return measurePair(oc, shapeById.get(a), shapeById.get(b), needMesh);
  };

  const balanceMembers = new Map();
  const memberOf = (role) => {
    if (!balanceMembers.size) {
      const part = partMeta.get("balance-complete");
      const painted = [];
      collectPaintedShapes(
        oc,
        part.solid,
        part.color,
        painted,
        part.catalogueStep,
      );
      for (const { role: r, shape } of painted)
        if (["staff", "collet", "hairspring"].includes(r)) {
          balanceMembers.set(r, shape);
          if (memo) signatures.set(shape, memo.hash(["member", part.solid, r]));
        }
    }
    return balanceMembers.get(role);
  };

  const envelopeSpec = {
    op: "cylinder",
    x: 0,
    y: 0,
    zMin: -5,
    radius: 13.7,
    height: 15,
    bore: 0,
  };

  function inspect(id) {
    const part = partMeta.get(id);
    const projection = projections.get(id);
    return inspectPart(
      oc,
      part,
      shapeById.get(part.id),
      tessellate,
      caseFittings.has(part.id) ? buildSolid(oc, envelopeSpec) : null,
      projection
        ? buildSolid(oc, {
            op: "cylinder",
            x: 0,
            y: 0,
            zMin: -2,
            radius: 14,
            bore: projection[0] + 0.005,
            height: 1.999,
          })
        : null,
    );
  }
  const motion = new Map();
  for (const pose of assembly.dynamicPoses ?? []) {
    motion.set(pose.id, () => {
      const escBase = shapeById.get("escape-wheel");
      const forkBase = shapeById.get("pallet-fork");
      const balBase = shapeById.get("balance-complete");
      const escMeta = partMeta.get("escape-wheel");
      const forkMeta = partMeta.get("pallet-fork");
      const balMeta = partMeta.get("balance-complete");

      const escR = rotateShapeAroundZ(
        oc,
        escBase,
        escMeta.pivotX,
        escMeta.pivotY,
        pose.escapeRad,
      );
      const forkR = rotateShapeAroundZ(
        oc,
        forkBase,
        forkMeta.pivotX,
        forkMeta.pivotY,
        pose.forkRad,
      );
      const balR = rotateShapeAroundZ(
        oc,
        balBase,
        balMeta.pivotX,
        balMeta.pivotY,
        pose.balanceRad,
      );

      const ef = measurePair(oc, escR, forkR, false);
      const fb = measurePair(oc, forkR, balR, false);
      const { status, note } = escapementStatus(pose, ef, fb);

      return {
        id: pose.id,
        name: pose.name,
        phase: pose.phase,
        escapeForkDistanceMm: ef.minDistanceMm,
        escapeForkOverlapMm3: ef.overlapVolumeMm3,
        forkBalanceDistanceMm: fb.minDistanceMm,
        forkBalanceOverlapMm3: fb.overlapVolumeMm3,
        status,
        note,
      };
    });
  }

  // 360° Oscillating Weight (509 069) full-circle clearance sweep (8 angles × 45°)
  motion.set("rotor-360", () => {
    const rotorShape = shapeById.get("oscillating-weight");
    const obstacles = [
      "balance-cock",
      "balance-screw",
      "ratchet-screw",
      "second-reduction-screw",
    ]
      .filter((id) => shapeById.has(id))
      .map((id) => shapeById.get(id));
    let minRotorClr = Infinity;
    let maxRotorOverlap = 0;
    for (let i = 0; i < 8; i++) {
      const ang = (i * Math.PI) / 4;
      const rot = rotateShapeAroundZ(oc, rotorShape, 0, 0, ang);
      for (const obs of obstacles) {
        const m = measurePair(oc, rot, obs, false);
        minRotorClr = Math.min(minRotorClr, m.minDistanceMm);
        maxRotorOverlap = Math.max(maxRotorOverlap, m.overlapVolumeMm3);
      }
    }
    const rotorOk = maxRotorOverlap <= 5e-4 && minRotorClr >= 0.03;
    return {
      id: "rotor-360",
      name: "9 · Rotor 360° sweep (8×45°)",
      phase: "Automatic 360°",
      escapeForkDistanceMm: minRotorClr,
      escapeForkOverlapMm3: maxRotorOverlap,
      forkBalanceDistanceMm: minRotorClr,
      forkBalanceOverlapMm3: 0,
      status: rotorOk ? "pass" : "fail",
      note: rotorOk
        ? `360° clear: min clearance ${(minRotorClr * 1000).toFixed(1)} µm over bridges & screws`
        : `Rotor interference in 360° sweep (${maxRotorOverlap.toFixed(5)} mm³)`,
    };
  });
  if (options.runDynamic !== false) {
    const drives = driveChecks(
      oc,
      assembly,
      partMeta,
      shapeById,
      measurePair,
      options.progress,
      buildSigned,
      derive,
    );
    for (const [id, check] of drives) motion.set(id, check);
  }
  // Coupled 3-stage Going Train gear mesh sweep (Barrel 84T → Center 14L/64T → Third 10L/75T → Fourth 8L)
  motion.set("train-pitch", () => {
    const barMeta = partMeta.get("barrel-complete");
    const thMeta = partMeta.get("third-wheel");
    const barS = shapeById.get("barrel-complete");
    const cenS = shapeById.get("center-wheel");
    const thS = shapeById.get("third-wheel");
    const f4S = shapeById.get("fourth-wheel");
    const stepCenter = (2 * Math.PI) / 64;
    let maxTrainOverlap = 0;
    let minTrainDist = Infinity;
    for (let i = 1; i <= 4; i++) {
      const dCenter = (stepCenter * i) / 4;
      const dBarrel = -dCenter / 6.0;
      const dThird = -dCenter * 6.4;
      const dFourth = dCenter * 60.0;
      const barR = rotateShapeAroundZ(
        oc,
        barS,
        barMeta.pivotX,
        barMeta.pivotY,
        dBarrel,
      );
      const cenR = rotateShapeAroundZ(oc, cenS, 0, 0, dCenter);
      const thR = rotateShapeAroundZ(
        oc,
        thS,
        thMeta.pivotX,
        thMeta.pivotY,
        dThird,
      );
      const f4R = rotateShapeAroundZ(oc, f4S, 0, 0, dFourth);
      for (const [a, b] of [
        [barR, cenR],
        [cenR, thR],
        [thR, f4R],
      ]) {
        const m = measurePair(oc, a, b, false);
        minTrainDist = Math.min(minTrainDist, m.minDistanceMm);
        maxTrainOverlap = Math.max(maxTrainOverlap, m.overlapVolumeMm3);
      }
    }
    const trainOk = maxTrainOverlap <= 0.005;
    return {
      id: "train-pitch",
      name: "11 · Going train coupled pitch",
      phase: "84:14 · 64:10 · 75:8",
      escapeForkDistanceMm: minTrainDist,
      escapeForkOverlapMm3: maxTrainOverlap,
      forkBalanceDistanceMm: minTrainDist,
      forkBalanceOverlapMm3: 0,
      status: trainOk ? "pass" : "fail",
      note: trainOk
        ? `Coupled 3-stage pitch sweep clear (max overlap ${maxTrainOverlap.toFixed(5)} mm³)`
        : `Going train tooth jam detected (${maxTrainOverlap.toFixed(5)} mm³)`,
    };
  });

  // Follow the lever through the eccentric stroke exactly as the viewer
  // animates it. The eye must keep riding the cam while the body clears
  // the bridge and rotor.
  motion.set("magic-lever-crank", () => {
    const strokes = (assembly.drivePoses ?? []).filter((p) =>
      p.id.startsWith("lever-"),
    );
    if (!strokes.length) throw new Error("Missing Magic Lever stroke samples");
    const place = (id, joint) =>
      derive(
        moveSolid(oc, shapeById.get(id), partMeta.get(id), joint),
        shapeById.get(id),
        "move",
        joint,
      );
    const eye = assembly.rules.find(
      (r) =>
        [r.partA, r.partB].includes("magic-lever") &&
        [r.partA, r.partB].includes("first-reduction"),
    ).kind;
    let minMlClr = Infinity;
    let maxMlOverlap = 0;
    let eyeMin = Infinity;
    let eyeMax = 0;
    for (const { motions } of strokes) {
      const lever = place("magic-lever", motions["magic-lever"]);
      const cam = place("first-reduction", motions["first-reduction"]);
      for (const id of ["train-bridge", "oscillating-weight"]) {
        const m = measurePair(oc, lever, shapeById.get(id), false);
        minMlClr = Math.min(minMlClr, m.minDistanceMm);
        maxMlOverlap = Math.max(maxMlOverlap, m.overlapVolumeMm3);
      }
      const m = measurePair(oc, lever, cam, false);
      eyeMin = Math.min(eyeMin, m.minDistanceMm);
      eyeMax = Math.max(eyeMax, m.minDistanceMm);
      maxMlOverlap = Math.max(maxMlOverlap, m.overlapVolumeMm3);
    }
    const seated = eyeMin >= eye.minMm * 0.75 && eyeMax <= eye.maxMm * 1.15;
    const mlOk = maxMlOverlap <= 5e-4 && minMlClr >= 0.04 && seated;
    return {
      id: "magic-lever-crank",
      name: "12 · Magic Lever eccentric stroke",
      phase: `${strokes.length} crank phases on the rendered path`,
      escapeForkDistanceMm: minMlClr,
      escapeForkOverlapMm3: maxMlOverlap,
      forkBalanceDistanceMm: eyeMin,
      forkBalanceOverlapMm3: 0,
      status: mlOk ? "pass" : "fail",
      note: mlOk
        ? `Full stroke clear: min ${(minMlClr * 1000).toFixed(1)} µm to bridge & rotor, eye ${(eyeMin * 1000).toFixed(1)}–${(eyeMax * 1000).toFixed(1)} µm on the cam`
        : !seated
          ? `Lever eye left the eccentric (${(eyeMin * 1000).toFixed(1)}–${(eyeMax * 1000).toFixed(1)} µm)`
          : `Magic Lever collision during stroke (${maxMlOverlap.toFixed(5)} mm³, min ${(minMlClr * 1000).toFixed(1)} µm)`,
    };
  });

  // Midnight Date (1/31) & 2:00 AM Bilingual Day Star (2/14) Rollover Sweep
  motion.set("calendar-rollover", () => {
    const ddS = shapeById.get("date-dial");
    const dsS = shapeById.get("day-disk-star");
    const hrS = shapeById.get("dial-holding-ring");
    const dgS = shapeById.get("date-dial-guard");
    const ddRot = rotateShapeAroundZ(oc, ddS, 0, 0, (2 * Math.PI) / 31);
    const dsRot = rotateShapeAroundZ(oc, dsS, 0, 0, (-4 * Math.PI) / 14);
    const m1 = measurePair(oc, ddRot, hrS, false);
    const m2 = measurePair(oc, ddRot, dsRot, false);
    const m3 = measurePair(oc, dsRot, dgS, false);
    const minCalClr = Math.min(
      m1.minDistanceMm,
      m2.minDistanceMm,
      m3.minDistanceMm,
    );
    const maxCalOverlap = Math.max(
      m1.overlapVolumeMm3,
      m2.overlapVolumeMm3,
      m3.overlapVolumeMm3,
    );
    // The day disk overhangs the date ring's printed edge by design.
    const calOk =
      maxCalOverlap <= 5e-4 &&
      Math.min(m1.minDistanceMm, m3.minDistanceMm) >= 0.03 &&
      m2.minDistanceMm >= 0.008;
    return {
      id: "calendar-rollover",
      name: "13 · Midnight day-date rollover",
      phase: "1/31 date · 2/14 bilingual day",
      escapeForkDistanceMm: minCalClr,
      escapeForkOverlapMm3: maxCalOverlap,
      forkBalanceDistanceMm: minCalClr,
      forkBalanceOverlapMm3: 0,
      status: calOk ? "pass" : "fail",
      note: calOk
        ? `Midnight date + 2AM bilingual day step clear: min ${(minCalClr * 1000).toFixed(1)} µm`
        : `Calendar rollover interference (${maxCalOverlap.toFixed(5)} mm³)`,
    };
  });

  // Coupled 4-stage Motion & Calendar Gear Mesh Sweep (Cannon 16T -> Minute 48T/12L -> Hour 48T -> Inter 24T/12L -> Date 48T)
  motion.set("motion-calendar-mesh", () => {
    const minMeta = partMeta.get("minute-wheel");
    const intMeta = partMeta.get("intermediate-date");
    const dwMeta = partMeta.get("date-driving-wheel");
    const canS = shapeById.get("cannon-pinion");
    const minS = shapeById.get("minute-wheel");
    const hrS = shapeById.get("hour-wheel");
    const intS = shapeById.get("intermediate-date");
    const dwS = shapeById.get("date-driving-wheel");
    const stepCan = (2 * Math.PI) / 16;
    let maxDialOverlap = 0;
    let minDialDist = Infinity;
    for (let i = 1; i <= 4; i++) {
      const dCan = (stepCan * i) / 4;
      const dMin = -dCan / 3.0;
      const dHr = dCan / 12.0;
      const dInt = -dHr * 2.0;
      const dDw = dHr * 0.5;
      const canR = rotateShapeAroundZ(oc, canS, 0, 0, dCan);
      const minR = rotateShapeAroundZ(
        oc,
        minS,
        minMeta.pivotX,
        minMeta.pivotY,
        dMin,
      );
      const hrR = rotateShapeAroundZ(oc, hrS, 0, 0, dHr);
      const intR = rotateShapeAroundZ(
        oc,
        intS,
        intMeta.pivotX,
        intMeta.pivotY,
        dInt,
      );
      const dwR = rotateShapeAroundZ(
        oc,
        dwS,
        dwMeta.pivotX,
        dwMeta.pivotY,
        dDw,
      );
      for (const [a, b] of [
        [canR, minR],
        [minR, hrR],
        [hrR, intR],
        [intR, dwR],
      ]) {
        const m = measurePair(oc, a, b, false);
        minDialDist = Math.min(minDialDist, m.minDistanceMm);
        maxDialOverlap = Math.max(maxDialOverlap, m.overlapVolumeMm3);
      }
    }
    const dialMeshOk = maxDialOverlap <= 0.005;
    return {
      id: "motion-calendar-mesh",
      name: "14 · Motion & calendar gear mesh",
      phase: "16:48 · 12:48 · 48:24 · 12:48",
      escapeForkDistanceMm: minDialDist,
      escapeForkOverlapMm3: maxDialOverlap,
      forkBalanceDistanceMm: minDialDist,
      forkBalanceOverlapMm3: 0,
      status: dialMeshOk ? "pass" : "fail",
      note: dialMeshOk
        ? `All 4 dial-side gear meshes clear over full pitch (max ${maxDialOverlap.toFixed(5)} mm³)`
        : `Dial-side gear mesh interference (${maxDialOverlap.toFixed(5)} mm³)`,
    };
  });
  motion.set("collet-seat", () => {
    const collet = memberOf("collet");
    const journal = measurePair(oc, collet, memberOf("staff"), false);
    const terminal = measurePair(oc, collet, memberOf("hairspring"), false);
    const captured = [journal, terminal].every(
      (m) => m.minDistanceMm < 1e-5 && m.overlapVolumeMm3 < 1e-8,
    );
    return {
      id: "collet-seat",
      name: "Balance · split collet",
      phase: "Staff and inner terminal",
      status: captured ? "pass" : "fail",
      escapeForkDistanceMm: journal.minDistanceMm,
      escapeForkOverlapMm3: journal.overlapVolumeMm3,
      forkBalanceDistanceMm: terminal.minDistanceMm,
      forkBalanceOverlapMm3: terminal.overlapVolumeMm3,
      note: captured
        ? "Collet touches staff and inner ribbon without overlap"
        : "Collet gap or solid interference",
    };
  });
  const contact = {
    oc,
    parts: partMeta,
    shapes: shapeById,
    build: buildSigned,
    rotate: rotateShapeAroundZ,
    measure: measurePair,
  };
  motion.set("click-unwind-lock", () => clickCheck(contact));
  motion.set("upper-diashock", () => checkKeeper(contact, true));
  motion.set("lower-diashock", () => checkKeeper(contact, false));
  motion.set("index-day", () => indexCheck(contact, true));
  motion.set("index-date", () => indexCheck(contact, false));

  return {
    motion,
    shapes: shapeById,
    run(job) {
      memo = options.memo ?? null;
      try {
        if (job.part) return inspect(job.part);
        if (job.fit) return measureParts(...job.fit, tessellate);
        return motion.get(job.motion)();
      } finally {
        memo = null;
      }
    },
  };
}

export const partKey = (memo, part, tessellate = true) =>
  memo.hash(["part", part, tessellate, projections.get(part.id) ?? null]);

export async function verifyAssembly(oc, assembly, options = {}) {
  const t0 = performance.now();
  const { tessellate = true, runDynamic = true, memo } = options;
  const inspector = createInspector(oc, assembly, options);
  const run = options.dispatch ?? inspector.run;
  const partMeta = new Map(assembly.parts.map((p) => [p.id, p]));
  const partReports = [];
  const meshes = {};
  const outsideGaps = [];
  let guardFaces;
  const posts = [];
  let globalZMin = Infinity;
  let globalZMax = -Infinity;

  // Level 1: Build B-Rep solids & check validity + mass properties
  async function build(part) {
    options.progress?.(`Build ${part.id}`);
    const key = memo && partKey(memo, part, tessellate);
    const cached = key && memo.parts.get(key);
    if (cached) return cached;
    const info = await run({ part: part.id });
    if (key) memo.parts.set(key, info);
    return info;
  }

  const parts = new Map(assembly.parts.map((p) => [p.id, build(p)]));
  async function fit(rule) {
    const [a, b] = await Promise.all([
      parts.get(rule.partA),
      parts.get(rule.partB),
    ]);
    options.progress?.(`Fit ${rule.partA} / ${rule.partB}`);
    // Disjoint boxes give an exact lower bound on clearance.
    const gap = aabbDistance(a.bb, b.bb);
    if (rule.kind.type === "must-not-touch" && gap >= rule.kind.minClearanceMm)
      return {
        minDistanceMm: gap,
        overlapVolumeMm3: 0,
        overlapDepthMm: 0,
        mesh: null,
      };
    return run({ fit: [rule.partA, rule.partB] });
  }

  // Fit checks can start before the last solid is built. Keep reports in assembly order.
  const unknown = assembly.rules.filter(
    (r) => !parts.has(r.partA) || !parts.has(r.partB),
  );
  if (unknown.length)
    throw new Error(
      "Mating rules name missing parts: " +
        unknown.map((r) => `${r.partA} / ${r.partB}`).join(", "),
    );
  const checks = assembly.measuredChecks ?? [];
  const unmeasurable = checks.filter(({ measure }) =>
    (measure.gap ?? (measure.floor ? [measure.floor] : [])).some(
      (id) => !parts.has(id),
    ),
  );
  if (unmeasurable.length)
    throw new Error(
      "Measured checks name missing parts: " +
        unmeasurable.map((c) => c.id).join(", "),
    );
  const rules = options.previewOnly ? [] : assembly.rules;
  const gapChecks = options.previewOnly
    ? []
    : checks.filter((c) => c.measure.gap);
  const ready = Promise.all(parts.values()).then((infos) => {
    for (const [i, part] of assembly.parts.entries()) {
      if (infos[i].mesh) meshes[part.id] = typedMesh(infos[i].mesh);
    }
    options.onBuilt?.(meshes);
    return infos;
  });
  const [infos, measurements, gaps, poseReports] = await Promise.all([
    ready,
    Promise.all(rules.map(fit)),
    Promise.all(
      gapChecks.map(async (c) => {
        await Promise.all(c.measure.gap.map((id) => parts.get(id)));
        return run({ fit: c.measure.gap });
      }),
    ),
    ready.then(() =>
      runDynamic && !options.previewOnly
        ? Promise.all(
            [...inspector.motion.keys()].map((motion) => run({ motion })),
          )
        : [],
    ),
  ]);

  for (const [i, part] of assembly.parts.entries()) {
    const info = infos[i];
    const projection = projections.get(part.id);
    const { valid, volumeMm3, bb, faceCount } = info;
    if (part.id === "date-dial-guard") guardFaces = info.guardFaces;
    if (caseFittings.has(part.id)) {
      outsideGaps.push({ id: part.id, distance: info.outside });
    } else if (!bb.empty) {
      if (projection) {
        const [, minMm, maxMm] = projection;
        const actualMm = -bb.zMin;
        posts.push({
          id: "post-" + part.id,
          name: part.name + " · projection",
          actualMm,
          minMm,
          maxMm,
          status:
            info.keepoutClear && actualMm >= minMm && actualMm <= maxMm
              ? "pass"
              : "fail",
          provenance: "Inferred",
          note: "Hand seat below z=0; only the coaxial post may project through the dial.",
        });
        globalZMin = Math.min(globalZMin, 0);
      } else globalZMin = Math.min(globalZMin, bb.zMin);
      globalZMax = Math.max(globalZMax, bb.zMax);
    }

    partReports.push({
      id: part.id,
      reference: part.reference,
      name: part.name,
      valid: Boolean(valid && volumeMm3 > 0),
      volumeMm3,
      massMg: volumeMm3 * part.densityGcm3,
      zMinMm: bb.zMin,
      zMaxMm: bb.zMax,
      faceCount,
    });
  }

  if (options.previewOnly) {
    const invalid = partReports.filter((p) => !p.valid);
    if (invalid.length)
      throw Error(
        "Invalid preview parts: " + invalid.map((p) => p.id).join(", "),
      );
    return { meshes };
  }

  const totalHeightMm = globalZMax > globalZMin ? globalZMax - globalZMin : 0;

  // Level 2: Stack & dimensional constraints
  const zMin = new Map(assembly.parts.map((p, i) => [p.id, infos[i].bb.zMin]));
  const gapOf = new Map(gapChecks.map((c, i) => [c, gaps[i].minDistanceMm]));
  const measured = (c) =>
    c.measure.gap
      ? gapOf.get(c)
      : c.measure.floor
        ? zMin.get(c.measure.floor)
        : totalHeightMm;
  const stackReports = [
    ...assembly.stackChecks.map((c) => ({ ...c, actual: c.actualMm })),
    ...checks.map((c) => ({ ...c, actual: measured(c) })),
  ].map((c) => {
    const ok = c.actual >= c.minMm && c.actual <= c.maxMm;
    return {
      id: c.id,
      name: c.name,
      actualMm: c.actual,
      minMm: c.minMm,
      maxMm: c.maxMm,
      status: ok ? "pass" : "fail",
      provenance: c.provenance,
      note: c.note,
    };
  });

  stackReports.push(...posts);

  // Levels 3 & 4: Pairwise mating interface & static assembly interference
  const pairReports = [];
  const interferenceMeshes = [];
  for (const [i, rule] of rules.entries()) {
    const pA = partMeta.get(rule.partA);
    const pB = partMeta.get(rule.partB);
    const m = measurements[i];
    const status = evaluateRule(rule, m);
    if (status !== "pass")
      options.progress?.(
        `Failed ${rule.partA} / ${rule.partB}: ${m.minDistanceMm} gap, ${m.overlapVolumeMm3} overlap`,
      );
    if (status === "fail" && m.mesh?.indices.length > 0) {
      interferenceMeshes.push({
        partA: rule.partA,
        partB: rule.partB,
        positions: m.mesh.positions,
        indices: m.mesh.indices,
      });
    }

    pairReports.push({
      partA: rule.partA,
      partB: rule.partB,
      refA: pA.reference,
      refB: pB.reference,
      ruleType: rule.kind.type,
      description: rule.description,
      status,
      minDistanceMm: m.minDistanceMm,
      overlapVolumeMm3: m.overlapVolumeMm3,
      overlapDepthMm: m.overlapDepthMm,
    });
  }

  // Level 5: Dynamic escapement cycle verification
  if (runDynamic) {
    const missing = requiredPoses.filter(
      (id) => !poseReports.some((p) => p.id === id),
    );
    if (missing.length)
      throw new Error("Missing mandatory CAD behaviors: " + missing.join(", "));
  }

  // Summarize all 6 levels
  const l1Pass = partReports.every((p) => p.valid);
  const l2Pass =
    posts.length === projections.size &&
    outsideGaps.length === caseFittings.size &&
    outsideGaps.every((g) => g.distance >= 0.25 && g.distance < 10) &&
    stackReports.every((s) => s.status === "pass") &&
    totalHeightMm <= assembly.maxHeightMm;
  const matingPairs = pairReports.filter(
    (p) => p.ruleType === "running-clearance" || p.ruleType === "fixed-joint",
  );
  const staticPairs = pairReports.filter(
    (p) =>
      p.ruleType === "must-not-touch" ||
      p.ruleType === "sliding-contact" ||
      p.ruleType === "intermittent-contact",
  );
  const l3Pass = matingPairs.every((p) => p.status === "pass");
  const l4Pass = staticPairs.every((p) => p.status === "pass");
  const l5Status = !runDynamic
    ? "unknown"
    : poseReports.every((p) => p.status === "pass")
      ? "pass"
      : "fail";
  const requiredBehavior = [
    "reserve",
    "slip",
    "torque",
    "stall-restart",
    "friction",
    "impulse",
    "rate-trim",
    "rotor-gravity",
    "bidirectional",
  ];
  const failedBehavior = requiredBehavior.filter(
    (name) => assembly.behaviorChecks?.[name] !== true,
  );
  if (!assembly.oscillatorSustained)
    failedBehavior.push("sustained oscillation");
  const l6Status = failedBehavior.length ? "fail" : "pass";

  const levels = [
    {
      level: 1,
      name: "Solid validity",
      status: l1Pass ? "pass" : "fail",
      detail: `${partReports.filter((p) => p.valid).length}/${partReports.length} valid B-Rep solids`,
    },
    {
      level: 2,
      name: "Vertical stack & dimensions",
      status: l2Pass ? "pass" : "fail",
      detail: `${totalHeightMm.toFixed(3)} / ${assembly.maxHeightMm.toFixed(2)} mm · ${stackReports.filter((s) => s.status === "pass").length}/${stackReports.length} checks`,
    },
    {
      level: 3,
      name: "Mating interfaces & pivots",
      status: l3Pass ? "pass" : "fail",
      detail: `${matingPairs.filter((p) => p.status === "pass").length}/${matingPairs.length} bearings & joints`,
    },
    {
      level: 4,
      name: "Static assembly clearances",
      status: l4Pass ? "pass" : "fail",
      detail: `${staticPairs.filter((p) => p.status === "pass").length}/${staticPairs.length} pairs clear`,
    },
    {
      level: 5,
      name: "Dynamic motion & sweeps",
      status: l5Status,
      detail: runDynamic
        ? `${poseReports.filter((p) => p.status === "pass").length}/${poseReports.length} poses (escapement, rotor, keyless, train, Magic Lever & calendar)`
        : "Not run",
    },
    {
      level: 6,
      name: "Mechanical behavior",
      status: l6Status,
      detail: failedBehavior.length
        ? "Failed or missing: " + failedBehavior.join(", ")
        : `Sustained ${assembly.steadyAmplitudeDeg.toFixed(1)}° · ${requiredBehavior.length} energy and rate checks`,
    },
  ];

  const report = {
    kernel: "Open CASCADE (replicad-opencascadejs)",
    elapsedMs: Math.round(performance.now() - t0),
    totalHeightMm:
      globalZMax - Math.min(globalZMin, ...posts.map((p) => -p.actualMm)),
    casingHeightMm: totalHeightMm,
    outsideGaps,
    guardFaces,
    maxHeightMm: assembly.maxHeightMm,
    levels,
    parts: partReports,
    pairs: pairReports,
    stack: stackReports,
    poses: poseReports,
    behaviorChecks: assembly.behaviorChecks,
  };

  return {
    report,
    meshes,
    interferenceMeshes,
    // Building every solid defeats reuse of cached parts; only STEP export needs them.
    shapes: options.collectShapes ? inspector.shapes.values() : undefined,
  };
}

export function buildShapes(oc, assembly) {
  return createInspector(oc, assembly, { runDynamic: false }).shapes.values();
}
