import { mkdirSync, writeFileSync } from "node:fs";
import { dirname, resolve } from "node:path";
import initOC from "replicad-opencascadejs";
import { loadElmExport } from "./elm.mjs";
import { exportStep, verifyAssembly } from "./kernel.mjs";

const args = new Set(process.argv.slice(2));
const flagValue = (name) => {
  const idx = process.argv.indexOf(name);
  return idx >= 0 ? process.argv[idx + 1] : null;
};

const modeAssembly = args.has("--assembly");
const modeEscapement = args.has("--escapement");
const stepOut = flagValue("--step");
const reportOut = flagValue("--report");
const runAll = !modeAssembly && !modeEscapement;

const assembly = await loadElmExport("CadExport");
const oc = await initOC();
const runDynamic = runAll || modeEscapement;
const { report, shapes } = await verifyAssembly(oc, assembly, {
  tessellate: false,
  runDynamic,
  collectShapes: Boolean(stepOut),
});

if (stepOut) {
  mkdirSync(dirname(resolve(stepOut)), { recursive: true });
  const stepText = exportStep(oc, shapes);
  writeFileSync(resolve(stepOut), stepText, "utf8");
  console.log(`STEP written: ${stepOut} (${stepText.length} bytes)`);
}

if (reportOut) {
  mkdirSync(dirname(resolve(reportOut)), { recursive: true });
  writeFileSync(resolve(reportOut), JSON.stringify(report, null, 2), "utf8");
  console.log(`Report written: ${reportOut}`);
}

console.log(`\n${assembly.name}`);
console.log(`Kernel: ${report.kernel} (${report.elapsedMs} ms)`);
console.log("─".repeat(66));
for (const l of report.levels) {
  const badge = l.status.toUpperCase().padEnd(7);
  console.log(`L${l.level}  ${l.name.padEnd(30)}  ${badge}  ${l.detail}`);
}

console.log("\nPARTS (B-Rep mass properties):");
for (const p of report.parts) {
  console.log(
    `  ${p.valid ? "OK  " : "FAIL"} ${p.reference.padEnd(10)} ${p.name.padEnd(34)} ${p.volumeMm3.toFixed(3).padStart(7)} mm³  ${p.massMg.toFixed(2).padStart(7)} mg  z=[${p.zMinMm.toFixed(3)}, ${p.zMaxMm.toFixed(3)}]`,
  );
}

const failedPairs = report.pairs.filter((p) => p.status !== "pass");
if (failedPairs.length) {
  console.log("\nPAIR FAILURES:");
  for (const p of failedPairs) {
    console.log(
      `  FAIL ${p.partA} ↔ ${p.partB} (${p.ruleType}): dist=${p.minDistanceMm.toFixed(5)} mm, overlap=${p.overlapVolumeMm3.toFixed(6)} mm³, depth=${p.overlapDepthMm.toFixed(4)} mm`,
    );
  }
}

const failedStack = report.stack.filter((s) => s.status !== "pass");
if (failedStack.length) {
  console.log("\nSTACK FAILURES:");
  for (const s of failedStack) {
    console.log(
      `  FAIL ${s.name}: actual=${s.actualMm.toFixed(4)} mm (allowed ${s.minMm.toFixed(4)}..${s.maxMm.toFixed(4)} mm)`,
    );
  }
}

const failedPoses = report.poses.filter((p) => p.status !== "pass");
if (failedPoses.length) {
  console.log("\nDYNAMIC MOTION FAILURES:");
  for (const p of failedPoses) {
    console.log(
      `  FAIL ${p.name}: efDist=${p.escapeForkDistanceMm.toFixed(5)} mm efVol=${p.escapeForkOverlapMm3.toFixed(6)} mm³ | fbDist=${p.forkBalanceDistanceMm.toFixed(5)} mm fbVol=${p.forkBalanceOverlapMm3.toFixed(6)} mm³ · ${p.note}`,
    );
  }
}

let ok = true;
if (modeAssembly)
  ok = [0, 1, 2, 3].every((i) => report.levels[i].status === "pass");
else if (modeEscapement) ok = report.levels[4].status === "pass";
else ok = report.levels.every((l) => l.status === "pass");

if (!ok) {
  process.exitCode = 1;
}
