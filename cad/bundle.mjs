import { requiredPoses } from "./kernel.mjs";

export const nominalKey = "0|0|0|0";

const hex = (buffer) =>
  Array.from(new Uint8Array(buffer), (x) =>
    x.toString(16).padStart(2, "0"),
  ).join("");

export async function digest(value) {
  const bytes =
    typeof value === "string" ? new TextEncoder().encode(value) : value;
  return hex(await crypto.subtle.digest("SHA-256", bytes));
}

// Normalize sub-nanometre trig noise between the Node and browser engines.
export function assemblyDigest(assembly) {
  return digest(
    JSON.stringify(assembly, (_, v) =>
      typeof v === "number" ? Math.round(v * 1e7) / 1e7 : v,
    ),
  );
}

// The digest covers the mesh layout, the report and the decoded mesh data.
export function contentText(bundle, dataDigest) {
  return (
    JSON.stringify([
      bundle.meshes,
      bundle.report ?? null,
      bundle.interferenceMeshes ?? [],
    ]) + dataDigest
  );
}

// Coordinates are quantized to 0.1 µm. Each piece stores successive
// differences, which deflate to under half the size of the JSON numbers
// and need no parsing.
const quantum = 1e4;

function* pieces(meshes, interferenceMeshes) {
  for (const mesh of Object.values(meshes)) yield* mesh.submeshes ?? [mesh];
  yield* interferenceMeshes;
}

const layout = ({ positions, indices, ...rest }) => ({
  ...rest,
  vertexCount: positions.length / 3,
  indexCount: indices.length,
});

export function encodeMeshes(meshes, interferenceMeshes) {
  const all = [...pieces(meshes, interferenceMeshes)];
  const values = all.reduce(
    (n, p) => n + p.positions.length + p.indices.length,
    0,
  );
  const data = new Int32Array(values);
  let k = 0;
  for (const { positions } of all)
    for (let i = 0; i < positions.length; i++)
      data[k++] =
        Math.round(positions[i] * quantum) -
        (i < 3 ? 0 : Math.round(positions[i - 3] * quantum));
  for (const { indices } of all)
    for (let i = 0; i < indices.length; i++)
      data[k++] = indices[i] - (i ? indices[i - 1] : 0);
  return {
    meshes: Object.fromEntries(
      Object.entries(meshes).map(([id, mesh]) => [
        id,
        mesh.submeshes
          ? { ...mesh, submeshes: mesh.submeshes.map(layout) }
          : layout(mesh),
      ]),
    ),
    interferenceMeshes: interferenceMeshes.map(layout),
    data: new Uint8Array(data.buffer),
  };
}

function decodeMeshes(bundle, bytes) {
  const data = new Int32Array(bytes.buffer, bytes.byteOffset, bytes.length / 4);
  const meshes = Object.fromEntries(
    Object.entries(bundle.meshes).map(([id, mesh]) => [
      id,
      mesh.submeshes
        ? { ...mesh, submeshes: mesh.submeshes.map((p) => ({ ...p })) }
        : { ...mesh },
    ]),
  );
  const interferenceMeshes = (bundle.interferenceMeshes ?? []).map((p) => ({
    ...p,
  }));
  const all = [...pieces(meshes, interferenceMeshes)];
  let vertices = 0,
    indices = 0;
  for (const p of all) {
    vertices += 3 * p.vertexCount;
    indices += p.indexCount;
  }
  if (data.length !== vertices + indices)
    throw new Error("CAD mesh data does not match its layout");
  const positions = new Float32Array(vertices);
  const index = new Uint32Array(indices);
  let k = 0,
    v = 0,
    t = 0;
  for (const p of all) {
    const n = 3 * p.vertexCount;
    let x = 0,
      y = 0,
      z = 0;
    for (let i = 0; i < n; i += 3) {
      x += data[k++];
      y += data[k++];
      z += data[k++];
      positions[v + i] = x / quantum;
      positions[v + i + 1] = y / quantum;
      positions[v + i + 2] = z / quantum;
    }
    p.positions = positions.subarray(v, v + n);
    v += n;
  }
  for (const p of all) {
    let last = 0;
    for (let i = 0; i < p.indexCount; i++) index[t + i] = last += data[k++];
    p.indices = index.subarray(t, t + p.indexCount);
    t += p.indexCount;
    delete p.vertexCount;
    delete p.indexCount;
  }
  return { ...bundle, meshes, interferenceMeshes };
}

async function inflate(bytes) {
  const stream = new Blob([bytes])
    .stream()
    .pipeThrough(new DecompressionStream("deflate"));
  return new Uint8Array(await new Response(stream).arrayBuffer());
}

// Pair the JSON layout with its deflated mesh data and check both.
export async function readBundle(meta, compressed) {
  const bytes = await inflate(compressed);
  if (meta.content !== (await digest(contentText(meta, await digest(bytes)))))
    throw new Error("CAD mesh or report content changed");
  return decodeMeshes(meta, bytes);
}

// A null source skips the geometry digest. Engines disagree in the
// last bit of trig, so only a build can compare it reproducibly.
export async function validateBundle(
  bundle,
  assembly,
  source = assemblyDigest(assembly),
) {
  const { key, report, meshes } = bundle;
  const expected = await source;
  if (key !== nominalKey || (expected !== null && bundle.source !== expected))
    throw new Error("CAD definitions changed");
  const isMechanical =
    (assembly.dynamicPoses?.length ?? 0) > 0 ||
    (assembly.drivePoses?.length ?? 0) > 0;
  if (
    report.levels.length !== 6 ||
    report.levels.some((level) => level.status !== "pass") ||
    (isMechanical &&
      !requiredPoses.every((id) =>
        report.poses.some((p) => p.id === id && p.status === "pass"),
      ))
  )
    throw new Error("Incomplete CAD verification");
  const ids = new Set(assembly.parts.map((p) => p.id));
  if (
    ids.size !== assembly.parts.length ||
    ids.size !== Object.keys(meshes).length ||
    ids.size !== report.parts.length
  )
    throw new Error("CAD part count mismatch");
  const steps = new Set();
  for (const part of assembly.parts) {
    const mesh = meshes[part.id];
    if (!mesh || !report.parts.some((p) => p.id === part.id && p.valid))
      throw new Error(`Unverified or missing ${part.id}`);
    for (const piece of mesh.submeshes ?? [mesh]) {
      if (
        !Number.isInteger(piece.step) ||
        piece.step < 0 ||
        piece.step > 56 ||
        !piece.positions.length ||
        !piece.indices.length
      )
        throw new Error(`Invalid ${part.id} mesh or service step`);
      steps.add(piece.step);
    }
  }
  // Verify every catalogueStep declared by this caliber's CAD parts has tessellated geometry.
  const expectedSteps = new Set(assembly.parts.map((p) => p.catalogueStep));
  for (const i of expectedSteps)
    if (!steps.has(i)) throw new Error(`No CAD geometry for service step ${i}`);
}
