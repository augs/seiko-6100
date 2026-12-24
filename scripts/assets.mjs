import { cpSync, mkdirSync } from "node:fs";

mkdirSync("public", { recursive: true });
cpSync("LICENSE", "public/LICENSE.txt");
cpSync("CREDITS.md", "public/CREDITS.md");
cpSync("node_modules/pdfjs-dist/wasm", "public/wasm", { recursive: true });
