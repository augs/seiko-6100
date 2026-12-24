#!/usr/bin/env node
import { createHash } from "node:crypto";
import {
  existsSync,
  mkdirSync,
  readFileSync,
  readdirSync,
  renameSync,
  rmSync,
  writeFileSync,
} from "node:fs";
import { dirname, resolve } from "node:path";
import { deflateSync } from "node:zlib";
import initOC from "replicad-opencascadejs";
import {
  assemblyDigest,
  contentText,
  encodeMeshes,
  nominalKey,
  readBundle,
  validateBundle,
} from "./bundle.mjs";
import { loadElmExport } from "./elm.mjs";
import { partKey, verifyAssembly } from "./kernel.mjs";
import { bakePool, hash } from "./bake-workers.mjs";

const root = resolve(new URL("..", import.meta.url).pathname);
const sha256 = (data) => createHash("sha256").update(data).digest("hex");

// Meshes and fit measurements depend only on these modules and on the
// Open CASCADE build. The bundle also depends on how it is encoded.
const geometryModules = [
  "kernel",
  "bake-workers",
  "drive",
  "returns",
  "contacts",
  "diashock",
  "ratchet",
  "service",
];
const bundleModules = [...geometryModules, "bundle", "bake"];

function sources(modules) {
  const lock = JSON.parse(
    readFileSync(resolve(root, "package-lock.json"), "utf8"),
  );
  const { version, integrity } =
    lock.packages["node_modules/replicad-opencascadejs"];
  return (
    modules
      .map((name) => readFileSync(resolve(root, `cad/${name}.mjs`), "utf8"))
      .join("\n") + `replicad-opencascadejs ${version} ${integrity}`
  );
}

const pick = ({ color, step, role, pivotX, pivotY, positions, indices }) => ({
  color,
  step,
  role,
  pivotX,
  pivotY,
  positions,
  indices,
});
const pickMesh = (mesh) =>
  mesh.submeshes
    ? {
        color: mesh.color,
        pivotX: mesh.pivotX,
        pivotY: mesh.pivotY,
        submeshes: mesh.submeshes.map(pick),
      }
    : pick(mesh);

// Encode once; the deflated mesh data and its JSON layout travel together.
function packBundle(fields, meshes, interferenceMeshes = []) {
  const encoded = encodeMeshes(
    Object.fromEntries(
      Object.entries(meshes).map(([id, mesh]) => [id, pickMesh(mesh)]),
    ),
    interferenceMeshes.map(({ partA, partB, positions, indices }) => ({
      partA,
      partB,
      positions,
      indices,
    })),
  );
  const meta = {
    ...fields,
    meshes: encoded.meshes,
    interferenceMeshes: encoded.interferenceMeshes,
  };
  meta.content = sha256(contentText(meta, sha256(encoded.data)));
  return { meta, bin: deflateSync(encoded.data, { level: 9 }) };
}

function writeBundle(base, { meta, bin }) {
  // The layout names the data's digest, so publish the data first.
  const json = JSON.stringify(meta);
  for (const [file, body] of [
    [base + ".bin", bin],
    [base + ".json", json],
  ]) {
    writeFileSync(file + "." + process.pid, body);
    renameSync(file + "." + process.pid, file);
  }
  return json.length + bin.length;
}

// Measurements and part meshes are pure functions of the solid specs and the
// geometry code, so they are kept across bakes under a digest of that code.
function openMemo(namespace) {
  const dir = resolve(root, "elm-stuff/cad-cache");
  mkdirSync(dir, { recursive: true });
  for (const name of readdirSync(dir))
    if (name !== namespace + ".json") rmSync(resolve(dir, name));
  const file = resolve(dir, namespace + ".json");
  const saved = existsSync(file)
    ? JSON.parse(readFileSync(file, "utf8"))
    : { run: 0, parts: {}, pairs: {} };
  const run = saved.run + 1;
  const table = (entries) => ({
    stats: { hit: 0, miss: 0 },
    has: (key) => key in entries,
    known: () =>
      Object.fromEntries(Object.entries(entries).map(([k, e]) => [k, e.value])),
    get(key) {
      const entry = entries[key];
      if (!entry) {
        this.stats.miss++;
        return undefined;
      }
      this.stats.hit++;
      entry.run = run;
      return entry.value;
    },
    set(key, value) {
      entries[key] = { run, value };
    },
  });
  const parts = table(saved.parts);
  const pairs = table(saved.pairs);
  return {
    hash,
    parts,
    pairs,
    save() {
      // Keep what the last three bakes touched.
      const recent = (entries) =>
        Object.fromEntries(
          Object.entries(entries).filter(([, e]) => e.run > run - 3),
        );
      const tmp = file + "." + process.pid;
      writeFileSync(
        tmp,
        JSON.stringify({
          run,
          parts: recent(saved.parts),
          pairs: recent(saved.pairs),
        }),
      );
      renameSync(tmp, file);
      return `parts ${parts.stats.hit}/${parts.stats.hit + parts.stats.miss} reused · ${Object.keys(recent(saved.pairs)).length} fits stored`;
    },
  };
}

// Synchronous, because the kernel holds the event loop until every check ends.
function writePreview(source, meshes) {
  const base = resolve(root, "elm-stuff", `cad-progress-${source}`);
  writeBundle(base, packBundle({ source }, meshes));
  return base + ".json";
}

async function bakeOne(entry, { generator, check, ensure, previewOnly, memo }) {
  const { id, target: relTarget, assembly } = entry;
  const target = resolve(root, relTarget);
  if (check || ensure) {
    try {
      const meta = JSON.parse(readFileSync(target + ".json", "utf8"));
      if (meta.generator !== generator)
        throw new Error("CAD baking code changed");
      await validateBundle(
        await readBundle(meta, readFileSync(target + ".bin")),
        assembly,
      );
      console.log(
        `[${id}] Verified CAD bundle matches Elm and Open CASCADE inputs.`,
      );
      return;
    } catch (e) {
      if (check) throw new Error(`[${id}] ${e.message}. Run npm run bake:cad.`);
      console.log(`[${id}] Rebuilding CAD: ${e.message}`);
    }
  }
  const source = await assemblyDigest(assembly);
  const stale = assembly.parts.filter((p) => !memo.parts.has(partKey(memo, p)));
  const pool = stale.length ? bakePool(assembly, memo, previewOnly) : null;
  let result;
  try {
    result = await verifyAssembly(pool ? null : await initOC(), assembly, {
      dispatch: pool?.dispatch,
      tessellate: true,
      runDynamic: !previewOnly,
      previewOnly,
      memo,
      onBuilt: (meshes) =>
        console.log(
          `[${id}] Development preview written:`,
          writePreview(source, meshes),
        ),
      progress: process.env.CAD_TRACE
        ? (line) => console.log(Math.round(performance.now() / 1000), id, line)
        : undefined,
    });
  } finally {
    await pool?.close();
  }
  const { report, meshes, interferenceMeshes } = result;

  if (!previewOnly && !report.levels.every((l) => l.status === "pass")) {
    for (const checkItem of [
      ...report.levels,
      ...report.pairs,
      ...report.poses,
      ...report.stack,
    ])
      if (checkItem.status !== "pass")
        console.error(
          `[${id}]`,
          checkItem.id ?? checkItem.name ?? checkItem.partA,
          checkItem.partB ?? "",
          checkItem.note ?? checkItem.detail ?? "",
        );
    console.error(`[${id}] Refusing to bake failing CAD verification!`);
    process.exit(1);
  }

  if (previewOnly) {
    console.log(
      `[${id}] Development preview only; fit and motion checks pending.`,
    );
    return;
  }

  const bundle = packBundle(
    { key: nominalKey, generator, source, report },
    meshes,
    interferenceMeshes,
  );
  await validateBundle(await readBundle(bundle.meta, bundle.bin), assembly);
  mkdirSync(dirname(target), { recursive: true });
  const bytes = writeBundle(target, bundle);
  console.log(
    `[${id}] Baked Open CASCADE CAD bundle: ${relTarget}.{json,bin} (${(bytes / 1024 / 1024).toFixed(2)} MB · ${report.parts.length} parts · ${report.elapsedMs} ms verified)`,
  );
}

async function main() {
  const calibers = await loadElmExport("CaliberExport");
  const filterArg = process.argv.find((a) => a.startsWith("--caliber="));
  const selectedId = filterArg ? filterArg.split("=")[1] : null;
  const targets = selectedId
    ? calibers.filter((c) => c.id === selectedId)
    : calibers;
  if (!targets.length) {
    throw new Error(`Unknown caliber: ${selectedId}`);
  }
  const generator = sha256(sources(bundleModules));
  const check = process.argv.includes("--check");
  const ensure = process.argv.includes("--ensure");
  const previewOnly = process.argv.includes("--preview");
  const memo = openMemo(sha256(sources(geometryModules)).slice(0, 24));
  try {
    for (const entry of targets) {
      await bakeOne(entry, { generator, check, ensure, previewOnly, memo });
    }
  } finally {
    if (!check) console.log("CAD cache:", memo.save());
  }
}

main().catch((err) => {
  console.error(err);
  process.exit(1);
});
