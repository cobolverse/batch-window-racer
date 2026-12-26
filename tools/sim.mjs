// node tools/sim.mjs [seconds]: the robot drives a whole night through RACE, on the
// CPU as the page runs it, and says how it went. CI fails if the night can't be won.
import { readFileSync } from "node:fs";
import { compile } from "../vendor/cobgl/cobgl.js";

const source = readFileSync(new URL("../cob/RACE.cbl", import.meta.url), "utf8");
const { code } = compile(source, { target: "js", file: "RACE" });
const { L, RUN } = new Function(code)();
const W = 960, H = 540, dt = 1 / 60;
Object.assign(L, { FRAME_DT: dt, SCREEN_W: W, SCREEN_H: H, AUTO_PILOT: 1 });
const text = (a) => Buffer.from(a).toString("latin1").trimEnd();
RUN();
L.START_KEY = 1; RUN(); L.START_KEY = 0;
let frames = 0, worst = 0, msgs = new Set(), sprites = 0, rowsFilled = 0;
const t0 = performance.now();
while (L.GAME_MODE < 3 && frames < 60 * (+process.argv[2] || 400)) {
  const a = performance.now(); RUN(); worst = Math.max(worst, performance.now() - a);
  frames++;
  msgs.add(text(L.HUD).slice(16, 48).trim());
  sprites = Math.max(sprites, L.SPRITE_COUNT);
  if (frames === 600) rowsFilled = [...L.ROW_W].slice(0, H).filter((w) => w > 0).length;
}
const ms = (performance.now() - t0) / frames;
const result = ["", "ENDED", "S322 no CPU", "S222 window closed"][L.RESULT] || `mode ${L.GAME_MODE}`;
console.log(`${result} after ${(frames / 60).toFixed(1)} s of driving (+${L.PENALTY} s penalty), window ${L.WINDOW_SECONDS ?? "?"} s`);
console.log(`segment ${Math.round(L.PLAYER_Z/200)}, place ${L.PLACE_NOW}, overtakes ${L.OVERTAKES}, near misses ${L.NEAR_MISSES}, worst RC ${L.RC_WORST}, CPU used ${L.CPU_USED.toFixed(1)}`);
console.log(`RACE takes ${ms.toFixed(3)} ms a frame on average, ${worst.toFixed(2)} ms at worst; up to ${sprites} sprites; ${rowsFilled}/${H} rows of road at 10 s`);
console.log("said:", [...msgs].filter(Boolean).slice(0, 40).join(" | "));
if (L.RESULT !== 1) process.exit(1);
