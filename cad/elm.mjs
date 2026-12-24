import { execFileSync } from "node:child_process";
import { mkdirSync, readFileSync } from "node:fs";
import { resolve } from "node:path";
import vm from "node:vm";

const root = resolve(new URL("..", import.meta.url).pathname);

// Compile an Elm worker exposing an `output` port and resolve its first value.
export function loadElmExport(module) {
  const out = resolve(root, `elm-stuff/${module}.js`);
  mkdirSync(resolve(root, "elm-stuff"), { recursive: true });
  execFileSync(
    "elm",
    ["make", `src/${module}.elm`, "--optimize", `--output=${out}`],
    { cwd: root, stdio: ["ignore", "pipe", "inherit"] },
  );
  const sandbox = { console, setTimeout, clearTimeout };
  vm.runInNewContext(readFileSync(out, "utf8"), sandbox);
  return new Promise((resolveValue, reject) => {
    const timer = setTimeout(
      () => reject(new Error(`Elm ${module} produced no output`)),
      5000,
    );
    sandbox.Elm[module].init().ports.output.subscribe((value) => {
      clearTimeout(timer);
      resolveValue(value);
    });
  });
}
