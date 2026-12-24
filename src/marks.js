import * as T from "three";

// Artwork uses the same XY registration in millimetres as the CAD solids.
// Only the upward-facing land gets UVs; the mark must not bleed into bores.
const stamps = {
  "oscillating-weight": {
    z: 4.48,
    url: new URL("./marks/rotor.svg", import.meta.url),
  },
  "train-bridge": {
    plane: "top-plane",
    url: new URL("./marks/bridge.svg", import.meta.url),
  },
  "main-plate": {
    plane: "engraving-land",
    url: new URL("./marks/plate.svg", import.meta.url),
  },
};
let ready;
export function loadStamps() {
  return (ready ??= Promise.all(
    Object.values(stamps).map(async (stamp) => {
      stamp.texture = await new T.TextureLoader().loadAsync(stamp.url.href);
      stamp.texture.anisotropy = 4;
    }),
  ));
}

export function engravingFor(id, assembly) {
  const stamp = stamps[id];
  if (!stamp) return null;
  const z = stamp.plane
    ? assembly.parts
        .find((p) => p.id === id)
        .datums.find((d) => d.name === stamp.plane).z
    : stamp.z;
  return { z, url: stamp.url };
}

export function imprint(id, geo, assembly) {
  const stamp = stamps[id];
  if (!stamp?.texture) return null;
  const { z } = engravingFor(id, assembly);
  const { position, normal } = geo.attributes;
  const uv = new Float32Array(position.count * 2);
  let marked = false;
  for (let i = 0; i < position.count; i++) {
    if (Math.abs(position.getZ(i) - z) > 0.0001 || normal.getZ(i) < 0.999)
      continue;
    uv[2 * i] = 0.5 + position.getX(i) / 28;
    uv[2 * i + 1] = 0.5 + position.getY(i) / 28;
    marked = true;
  }
  if (!marked) return null;
  geo.setAttribute("uv", new T.BufferAttribute(uv, 2));
  return stamp.texture;
}
