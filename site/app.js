import { compile, withDial, CobolError } from "./cobgl/cobgl.js";
import { createStage } from "./cobgl/stage.js";
import { editor } from "./editor.js";
import { readCut, writeCut } from "./cut.js";
import { createPace } from "./pace.js";
import { createSound } from "./sound.js";

// The COBOL, in the order of the tabs. RACE runs on the CPU; the rest on the GPU.
const PROGRAMS = [
  { name: "RACE", js: true, what: "The game. Your job's car is at the top: change it while you drive. Below that, the night's job stream, the physics, and what the camera sees." },
  { name: "ROAD", what: "Paints the sky, the raised floor, the road and the tunnels, one pixel at a time, from the rows RACE worked out." },
  { name: "CARS", what: "Puts every sprite RACE placed on the screen: two triangles each, CALLed once per corner." },
  { name: "BODY", what: "Paints inside each sprite: the jobs, your job, racks, tape drives, gantries, the ABENDs and the sparks." },
  { name: "LENS", what: "Looks at the picture through a lens that shakes, tilts and smears with speed, and prints the console on top." },
];
const $ = (s) => document.querySelector(s);
const still = matchMedia("(prefers-reduced-motion: reduce)");
const text = async (url) => { const r = await fetch(url); if (!r.ok) throw new Error(`${url}: ${r.status}`); return r.text(); };
const original = Object.fromEntries(await Promise.all(PROGRAMS.map(async ({ name }) => [name, await text(`cob/${name}.cbl`)])));
const sources = { ...original }, running = { ...original };
const latin = new TextDecoder("latin1");

/* ---- RACE, on this side of the GPU. A half-typed loop could freeze the page, so a new
   version first drives a few frames in a worker. */
const WORKER = URL.createObjectURL(new Blob([`onmessage = ({ data }) => {
  try {
    const { L, RUN } = new Function(data)();
    Object.assign(L, { FRAME_DT: 1 / 60, SCREEN_W: 640, SCREEN_H: 360, AUTO_PILOT: 1 });
    for (let i = 0; i < 4; i++) RUN();
    L.START_KEY = 1; RUN(); L.START_KEY = 0;
    for (let i = 0; i < 300; i++) RUN();
    postMessage("");
  } catch (e) { postMessage(e.message); }
};`], { type: "text/javascript" }));
async function cpuProgram(source) {
  const made = compile(source, { target: "js", file: "RACE" });
  const wrong = await new Promise((done) => {
    const w = new Worker(WORKER), end = (m) => { clearTimeout(timer); w.terminate(); done(m); };
    const timer = setTimeout(() => end("This version never gets to its GOBACK."), 2500);
    w.onmessage = (e) => end(e.data);
    w.onerror = (e) => end(e.message);
    w.postMessage(made.code);
  });
  if (wrong) throw new Error(wrong);
  const { L, RUN } = new Function(made.code)();
  for (const n of ["FRAME_DT", "STEER", "GAME_MODE", "ROW_X", "SPR_X", "HUD"]) if (!(n in L)) throw new Error(`The page needs ${n.replaceAll("_", "-")} in the LINKAGE SECTION of RACE.`);
  return { L, RUN, linkage: made.linkage, dials: made.dials };
}
let race = await cpuProgram(original.RACE);
/** Carry the night over to a new version of RACE, so that an edit doesn't lose your place. */
function carry(from, to) {
  for (const [k, v] of Object.entries(from.L)) {
    if (!(k in to.L)) continue;
    if (typeof v === "number") to.L[k] = v;
    else if (ArrayBuffer.isView(v) && to.L[k].length === v.length && !(v instanceof Uint8Array)) to.L[k].set(v);
  }
}

/* ---- the stage */
let stage = null;
const passes = (from) => [
  { name: "ROAD", pixel: from.ROAD, file: "ROAD", to: "WORLD" },
  { name: "CARS", vertex: from.CARS, vertexFile: "CARS", pixel: from.BODY, file: "BODY", to: "WORLD", mode: "triangles", count: 6, instances: 320, blend: "over" },
  { name: "LENS", pixel: from.LENS, file: "LENS" },
];
function sorry(message) { $("#sorry").textContent = message; $("#sorry").hidden = false; }
try { stage = createStage($("#screen"), { pixelRatio: 1 }); }
catch { sorry("This browser has no WebGL 2, so the COBOL has no graphics card to draw on."); }
let made = null;
if (stage) {
  const r = stage.edit(passes(original));
  if (!r.ok) sorry(`${r.error.file} line ${r.error.line}: ${r.error.message}`);
  else made = r.passes;
}

/** Try a new version of one program. Returns null, or what is wrong; then the old one keeps running. */
async function run(name, source) {
  try {
    if (name === "RACE") {
      const next = await cpuProgram(source);
      if (sources.RACE !== source) return null;
      carry(race, next);
      race = next;
    } else if (stage) {
      const r = stage.edit(passes({ ...running, [name]: source }));
      if (!r.ok) return r.error;
      made = r.passes;
    }
  } catch (e) {
    return { message: e.message, line: e instanceof CobolError ? e.line : 0, file: e.file };
  }
  running[name] = source;
  return null;
}

/* ---- the controls: keys, a gamepad, or the buttons on a touch screen */
const held = new Set(), touch = new Set();
let startPressed = false, paused = false, touchy = false;
const typing = () => document.activeElement?.matches("textarea, input[type=range]");
const KEYS = { ArrowLeft: "left", a: "left", A: "left", ArrowRight: "right", d: "right", D: "right", ArrowUp: "go", w: "go", W: "go",
  ArrowDown: "brake", s: "brake", S: "brake", " ": "boost", Shift: "boost" };
addEventListener("keydown", (e) => {
  if (typing() || e.ctrlKey || e.metaKey || e.altKey) return;
  if (e.target.closest("button, a") && (e.key === " " || e.key === "Enter")) return;
  if (KEYS[e.key]) { held.add(KEYS[e.key]); e.preventDefault(); }
  if (e.key === "Enter") { startPressed = true; sound.start(); e.preventDefault(); }
  if (e.key === "p" || e.key === "P" || e.key === "Escape") setPaused(!paused);
  if (e.key === "m" || e.key === "M") setMuted(!sound.muted);
});
addEventListener("keyup", (e) => { if (KEYS[e.key]) held.delete(KEYS[e.key]); });
addEventListener("blur", () => held.clear());
document.addEventListener("visibilitychange", () => { if (document.hidden) setPaused(true); });
for (const b of $("#pad").children) {
  const on = (e) => { e.preventDefault(); touch.add(b.dataset.key); b.classList.add("on"); sound.start(); };
  const off = () => { touch.delete(b.dataset.key); b.classList.remove("on"); };
  b.addEventListener("pointerdown", on); b.addEventListener("pointerup", off); b.addEventListener("pointercancel", off); b.addEventListener("pointerleave", off);
}
addEventListener("pointerdown", (e) => { if (e.pointerType === "touch" && !touchy) { touchy = true; document.documentElement.classList.add("touch"); } }, { capture: true });
$("#start").onclick = () => { startPressed = true; sound.start(); $("#screen").focus?.(); document.activeElement.blur(); };
function controls() {
  const pad = [...(navigator.getGamepads?.() ?? [])].find(Boolean);
  let steer = (held.has("right") || touch.has("right") ? 1 : 0) - (held.has("left") || touch.has("left") ? 1 : 0);
  let go = held.has("go") ? 1 : 0, brake = held.has("brake") || touch.has("brake") ? 1 : 0, boost = held.has("boost") || touch.has("boost") ? 1 : 0;
  if (touchy && !brake) go = 1;                   // on a phone the job always has its foot down
  if (pad) {
    const x = pad.axes[0] ?? 0;
    if (Math.abs(x) > 0.12) steer = x;
    go = Math.max(go, pad.buttons[7]?.value ?? 0, pad.buttons[0]?.pressed ? 1 : 0);
    brake = Math.max(brake, pad.buttons[6]?.value ?? 0);
    if (pad.buttons[1]?.pressed || pad.buttons[5]?.pressed) boost = 1;
    if (pad.buttons[9]?.pressed) startPressed = true;
  }
  return { steer: Math.max(-1, Math.min(1, steer)), go, brake, boost };
}
const sound = createSound();
function setMuted(m) { sound.muted = m; $("#mute").setAttribute("aria-pressed", m); }
function setPaused(p) { paused = p; $("#pause").setAttribute("aria-pressed", p); }
$("#mute").onclick = () => setMuted(!sound.muted);
$("#pause").onclick = () => setPaused(!paused);
$("#full").onclick = () => (document.fullscreenElement ? document.exitFullscreen() : $("#app").requestFullscreen?.());
$("#code-toggle").onclick = () => { const on = $("#app").classList.toggle("no-code"); $("#code-toggle").setAttribute("aria-pressed", !on); };

/* ---- one frame: RACE, then the GPU */
const names = (record) => race.linkage.find((r) => r.name === record).fields;
function interleave(L, ids, n) {
  const out = new Float32Array(n * ids.length);
  for (let i = 0; i < n; i++) for (let k = 0; k < ids.length; k++) out[i * ids.length + k] = L[ids[k]][i];
  return out;
}
/** A record of text from RACE, field by field as the GPU program lays it out. */
function words(bytes, record) {
  const v = {};
  for (const f of record.fields) v[f.name] = latin.decode(bytes.subarray(f.at, f.at + f.bytes));
  return v;
}
let last = performance.now(), quality = 1, frames = 0;
const pace = createPace();
function fit() {
  const box = $("#screen"), ratio = Math.min(devicePixelRatio || 1, 2);
  const w = box.clientWidth * ratio, h = box.clientHeight * ratio;
  const k = Math.min(1, Math.sqrt(1.0e6 / (w * h))) * quality * (window.racer?.scale ?? 1);           // about 1330 by 750 at most
  stage.size = [Math.max(64, Math.round(w * k)), Math.max(36, Math.min(1200, Math.round(h * k)))];
}
let failing = "";
function frame(now) {
  requestAnimationFrame(frame);
  const took = now - last, dt = Math.min(0.05, took / 1000);
  last = now;
  if (paused || !stage || !made) return;
  quality = window.racer?.fixed ? 1 : pace(took, true);
  fit();
  const [W, H] = stage.size, L = race.L, c = controls();
  Object.assign(L, { FRAME_DT: dt, SCREEN_W: W, SCREEN_H: H, STEER: c.steer, THROTTLE: c.go, BRAKE: c.brake, BOOST: c.boost,
    START_KEY: startPressed ? 1 : 0, AUTO_PILOT: typing() || window.racer?.robot ? 1 : 0 });
  startPressed = false;
  try { race.RUN(); failing = ""; }
  catch (e) { if (failing !== e.message) { failing = e.message; say(`RACE: ${e.message}`, true); } return; }
  $("#start-card").hidden = L.GAME_MODE === 1 || L.GAME_MODE === 2;
  if ($("#start-card").classList.toggle("again", L.GAME_MODE > 2) !== (($("#start").textContent === "Run the night again"))) $("#start").textContent = L.GAME_MODE > 2 ? "Run the night again" : "Submit the job";
  sound.update(L, L.GAME_MODE === 2);
  const v = {};
  for (const f of [...names("SCENE")]) v[f.name] = L[f.id];
  if (still.matches) { v["SHAKE-X"] *= 0.2; v["SHAKE-Y"] *= 0.2; v.ROLL *= 0.3; v["FLASH-NOW"] *= 0.3; }
  v.ROWS = interleave(L, ["ROW_X", "ROW_W", "ROW_Z", "ROW_S"], 1200);
  v["ROW-LOOKS"] = interleave(L, ["ROW_PIT", "ROW_TUNNEL", "ROW_STEP", "ROW_CURVE"], 1200);
  v.SPRITES = interleave(L, ["SPR_X", "SPR_Y", "SPR_W", "SPR_H"], 320);
  v["SPRITE-LOOKS"] = interleave(L, ["SPR_KIND", "SPR_CLIP", "SPR_SEED", "SPR_FOG"], 320);
  const gpu = (pass, record) => made.find((p) => p.name === pass).pixel.linkage.find((r) => r.name === record);
  Object.assign(v, words(L.TAGS, gpu("CARS", "TAGS")), words(L.HUD, gpu("LENS", "HUD")));
  try { stage.frame(v); }
  catch (e) { if (failing !== e.message) { failing = e.message; say(e.message, true); } }
  frames++;
}

/* ---- the code */
let open = "RACE", dialsOf = "", dialsNow = [];
const page = editor($("#src"), { label: "COBOL source", onChange: changed });
function say(message, bad = false) { $("#said").textContent = message; $("#said").className = bad ? "bad" : ""; }
async function changed(source) {
  const name = open;
  sources[name] = source;
  const begun = performance.now(), wrong = await run(name, source);
  if (sources[name] !== source) return;
  mine();
  if (name !== open) return;
  if (wrong) {
    page.mark(wrong.file === name || !wrong.file ? wrong.line : 0);
    say(`${wrong.line ? `Line ${wrong.line}: ` : ""}${wrong.message} The last version that worked is still driving.`, true);
  } else {
    page.mark(0);
    say(source === original[name] ? "This is the original." : `Compiled in ${Math.max(1, Math.round(performance.now() - begun))} ms and on the road.`);
    drawDials();
  }
}
function mine() {
  for (const b of $("#tabs").children) b.classList.toggle("mine", sources[b.dataset.name] !== original[b.dataset.name]);
  $("#undo").disabled = sources[open] === original[open];
}
function dialsFor(name) {
  const js = PROGRAMS.find((p) => p.name === name).js;
  return compile(running[name], js ? { target: "js" } : { memory: true, dials: true }).dials.filter((d) => d.min !== null && d.max !== null);
}
function drawDials() {
  let dials = [];
  try { dials = dialsFor(open); } catch { return; }
  const shape = open + dials.map((d) => [d.name, d.min, d.max]).join();
  if (shape !== dialsOf) {
    dialsOf = shape;
    $("#dials").replaceChildren(...dials.map((d) => {
      const label = document.createElement("label"), out = document.createElement("output"), input = document.createElement("input");
      input.type = "range"; input.min = d.min; input.max = d.max; input.step = d.type === "int" ? 1 : (d.max - d.min) / 400; input.dataset.name = d.name;
      input.addEventListener("input", () => {
        const now = dialsNow.find((x) => x.name === d.name);
        if (!now || page.waiting) return;
        page.set(withDial(running[open], now, +input.value), { keep: true });
        changed(page.text);
      });
      // Let go of a slider and the keys drive again.
      input.addEventListener("change", () => input.blur());
      label.append(d.name, out, input);
      return label;
    }));
  }
  dialsNow = dials;
  for (const d of dials) {
    const input = $(`#dials input[data-name="${CSS.escape(d.name)}"]`);
    if (document.activeElement !== input) input.value = d.value;
    input.previousElementSibling.textContent = +(+d.value).toFixed(3);
  }
}
function show(name) {
  page.flush();
  open = name;
  for (const b of $("#tabs").children) { b.setAttribute("aria-selected", b.dataset.name === name); b.tabIndex = b.dataset.name === name ? 0 : -1; }
  $("#what").textContent = PROGRAMS.find((x) => x.name === name).what;
  page.set(sources[name]);
  mine();
  if (sources[name] !== running[name]) changed(sources[name]);
  else { say(`${sources[name].trimEnd().split("\n").length} lines of COBOL. Change any of them.`); drawDials(); }
  const at = sources[name].split("\n").findIndex((l) => /Change these while you drive/.test(l));
  if (at > 0) page.show(at + 6);
}
$("#tabs").replaceChildren(...PROGRAMS.map(({ name }) => {
  const b = document.createElement("button");
  b.type = "button"; b.role = "tab"; b.dataset.name = name; b.textContent = name;
  b.onclick = () => show(name);
  return b;
}));
$("#tabs").addEventListener("keydown", (e) => {
  const step = { ArrowRight: 1, ArrowLeft: -1 }[e.key];
  if (!step) return;
  const all = [...$("#tabs").children], next = all[(all.indexOf(document.activeElement) + step + all.length) % all.length];
  next.focus(); next.click();
});
$("#undo").onclick = () => { page.set(original[open], { keep: true }); changed(original[open]); };
$("#share").onclick = async () => {
  page.flush();
  const changedOnes = Object.fromEntries(Object.entries(running).filter(([n, s]) => s !== original[n]));
  const url = new URL(location.href);
  url.hash = Object.keys(changedOnes).length ? await writeCut(changedOnes) : "";
  try { await navigator.clipboard.writeText(url.href); say(Object.keys(changedOnes).length ? "Copied. The link holds your COBOL." : "Copied. You haven't changed anything yet, so it opens the original."); }
  catch { history.replaceState(null, "", url.href); say("The link is in the address bar now."); }
};

/* ---- go */
$("#screen").addEventListener("webglcontextlost", () => sorry("The graphics card gave up on that program. Reload the page to start again."));
$("#screen").addEventListener("webglcontextrestored", () => { $("#sorry").hidden = true; });
if (matchMedia("(max-width: 900px)").matches) { $("#app").classList.add("no-code"); $("#code-toggle").setAttribute("aria-pressed", false); }
show("RACE");
if (location.hash.length > 1) {
  const theirs = await readCut(location.hash, PROGRAMS.map((p) => p.name));
  for (const [name, source] of Object.entries(theirs)) {
    sources[name] = source;
    const wrong = await run(name, source);
    if (wrong) say(`${name}: ${wrong.message}`, true);
  }
  if (Object.keys(theirs).length) { $("#app").classList.remove("no-code"); show(Object.keys(theirs)[0]); }
}
addEventListener("hashchange", () => location.reload());
requestAnimationFrame(frame);
// For check.mjs.
window.racer = { stage, robot: false, get L() { return race.L; }, RUN: () => race.RUN(), get frames() { return frames; }, press: (k) => held.add(k), lift: (k) => held.delete(k), start: () => { startPressed = true; } };
