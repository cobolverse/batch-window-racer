// node tools/glsl.mjs: compiles every GPU program the way the page does and has Khronos's
// glslangValidator check the GLSL. Skips the check if glslangValidator isn't installed.
import { readFileSync, writeFileSync, mkdtempSync } from "node:fs";
import { execFileSync } from "node:child_process";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { compile } from "../vendor/cobgl/cobgl.js";

const read = (n) => readFileSync(new URL(`../cob/${n}.cbl`, import.meta.url), "utf8");
const options = { memory: true, dials: true };
const vertex = compile(read("CARS"), { ...options, file: "CARS" });
const shaders = [
  ["ROAD.frag", compile(read("ROAD"), { ...options, file: "ROAD" })],
  ["CARS.vert", vertex],
  ["BODY.frag", compile(read("BODY"), { ...options, file: "BODY", from: vertex })],
  ["LENS.frag", compile(read("LENS"), { ...options, file: "LENS" })],
];
const dir = mkdtempSync(join(tmpdir(), "bwr-"));
let have = true;
try { execFileSync("glslangValidator", ["--version"], { stdio: "ignore" }); } catch { have = false; }
for (const [file, made] of shaders) {
  writeFileSync(join(dir, file), made.code);
  if (have) execFileSync("glslangValidator", [join(dir, file)], { stdio: "inherit" });
  console.log(`${file}: ${made.code.length} characters of GLSL, ${made.dials.length} dials, ${made.ms.toFixed(0)} ms${have ? ", valid" : ""}`);
}
