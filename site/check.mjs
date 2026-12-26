// node site/check.mjs _site: opens the built game in Chrome and plays it as a visitor would.
// Fails on a script error, a failed request, a shader that doesn't build, sideways scrolling or a
// failed step. SHOTS=dir keeps a picture of each moment.
import { createServer } from "node:http";
import { readFile, mkdir } from "node:fs/promises";
import { createRequire } from "node:module";
import { join, extname, normalize } from "node:path";
import assert from "node:assert/strict";

const require = createRequire(import.meta.url), dir = process.argv[2] || "_site", { SHOTS } = process.env;
const TYPES = { ".html": "text/html; charset=utf-8", ".js": "text/javascript", ".css": "text/css", ".woff2": "font/woff2", ".cbl": "text/plain" };
let chromium, options = {};
try { ({ chromium } = require("playwright")); } catch { ({ chromium } = require("playwright-core")); options = { channel: "chrome" }; }

const server = createServer(async (req, res) => {
  const path = new URL(req.url, "http://x").pathname, file = path.endsWith("/") ? `${path}index.html` : path;
  try { res.writeHead(200, { "content-type": TYPES[extname(file)] || "text/plain; charset=utf-8" }).end(await readFile(join(dir, normalize(file)))); }
  catch { res.writeHead(404).end(); }
}).listen(0);
const url = `http://localhost:${server.address().port}/`;
const browser = await chromium.launch({ ...options, args: ["--use-gl=angle", "--use-angle=swiftshader", "--enable-unsafe-swiftshader", "--autoplay-policy=no-user-gesture-required"] });
if (SHOTS) await mkdir(`${SHOTS}/jpg`, { recursive: true });

async function visit(name, context, steps) {
  const page = await context.newPage(), problems = [];
  page.on("pageerror", (e) => problems.push(`script error: ${e.message}`));
  page.on("console", (m) => m.type() === "error" && problems.push(`console: ${m.text()}`));
  page.on("response", (r) => r.status() >= 400 && problems.push(`${r.status()} ${r.url()}`));
  try {
    await page.goto(url);
    await page.waitForFunction(() => window.racer?.frames > 5, null, { timeout: 90000 });
    await page.evaluate(() => { racer.scale = 0.35; racer.fixed = true; });
    assert.equal(await page.locator("#sorry").isVisible(), false, await page.locator("#sorry").textContent());
    await steps(page);
    const over = await page.evaluate(() => document.documentElement.scrollWidth - document.documentElement.clientWidth);
    if (over > 0) problems.push(`the page scrolls sideways by ${over}px`);
  } catch (e) { problems.push(e.stack || e.message); }
  console.log(`${name}: ${problems.length ? "FAILED" : "ok"}`);
  for (const p of problems) console.log(`  ${p}`);
  await context.close();
  return problems.length;
}
// Chrome draws with SwiftShader here, on the CPU, so the checks play at a few pixels and
// go up to full size for each picture.
const shot = async (page, name) => {
  if (!SHOTS) return;
  await page.evaluate(() => { racer.scale = 1; });
  await frames(page, 3);
  await page.locator("#stage").screenshot({ path: `${SHOTS}/${name}.png` });
  await page.locator("#stage").screenshot({ path: `${SHOTS}/jpg/${name}.jpg`, type: "jpeg", quality: 70 });
  await page.evaluate(() => { racer.scale = 0.35; });
};
const frames = (page, n) => page.evaluate((n) => new Promise((r) => { const f = () => (n-- ? requestAnimationFrame(f) : r()); f(); }), n);
const colours = (page) => page.evaluate(() => {
  const p = racer.stage.read(), seen = new Set();
  for (let i = 0; i < p.length; i += 4 * 61) seen.add([0, 1, 2].map((c) => Math.round(p[i + c] * 15)).join());
  return seen.size;
});
const hud = (page) => page.evaluate(() => { const b = racer.L.HUD; return { step: new TextDecoder("latin1").decode(b.subarray(0, 16)).trim(), msg: new TextDecoder("latin1").decode(b.subarray(16, 48)).trim() }; });
const L = (page, k) => page.evaluate((k) => racer.L[k], k);
/** Jump the race to the first segment of a step, as if you had driven there. */
const jump = (page, step, extra = 0) => page.evaluate(([step, extra]) => {
  // Look in title mode, which runs into nothing and keeps no time.
  const L = racer.L, dec = new TextDecoder("latin1");
  L.GAME_MODE = 0;
  for (let s = 10; s < 4000; s += 2) {
    L.PLAYER_Z = s * 200; L.FRAME_DT = 0.001; racer.RUN();
    if (dec.decode(L.HUD.subarray(0, 16)).trim() === step) {
      Object.assign(L, { GAME_MODE: 2, PLAYER_Z: (s + extra) * 200, SPEED: 9000, RACE_CLOCK: 20, PENALTY: 0, RC: 0, CPU_USED: 0 });
      return s;
    }
  }
  return -1;
}, [step, extra]);

const desk = { viewport: { width: 1400, height: 820 }, permissions: ["clipboard-read", "clipboard-write"] };
const results = [];
results.push(await visit("title, start, drive and boost", await browser.newContext(desk), async (page) => {
  await frames(page, 30);
  const fps = await page.evaluate(async () => { racer.scale = 1; const a = racer.frames, t = performance.now(); await new Promise((r) => setTimeout(r, 3000)); return (racer.frames - a) / (performance.now() - t) * 1000; });
  console.log(`  ${fps.toFixed(1)} frames a second at ${await page.evaluate(() => racer.stage.size.join(" by "))} in SwiftShader`);
  assert.ok(await colours(page) > 12, "the title picture is nearly one colour");
  assert.equal(await L(page, "GAME_MODE"), 0);
  await shot(page, "01-title");
  await page.click("#start");
  await frames(page, 10);
  assert.equal(await L(page, "GAME_MODE"), 1, "Submit didn't start the countdown");
  await shot(page, "02-countdown");
  await page.waitForFunction(() => racer.L.GAME_MODE === 2, null, { timeout: 150000 });
  await page.keyboard.down("ArrowUp");
  await page.waitForFunction(() => racer.L.KMH_NOW > 150, null, { timeout: 150000 });
  await shot(page, "03-racing");
  await page.keyboard.down("ArrowLeft"); await frames(page, 15); await page.keyboard.up("ArrowLeft");
  assert.ok(await L(page, "PLAYER_X") < -0.05, "steering left didn't move the job");
  await page.keyboard.down(" "); await frames(page, 6);
  assert.equal(await L(page, "BOOSTING"), 1, "space didn't boost");
  await shot(page, "04-boost");
  await page.keyboard.up(" ");
  await page.keyboard.up("ArrowUp");
}));
results.push(await visit("the night: tunnel, pit, ABENDs, the end", await browser.newContext(desk), async (page) => {
  await page.evaluate(() => { racer.start(); racer.robot = true; });
  await page.waitForFunction(() => racer.L.GAME_MODE === 2, null, { timeout: 150000 });
  for (const [step, extra, name] of [["STEP020 DFSORT", 40, "05-sort-bends"], ["STEP030 IEBGENER", 20, "06-hills"], ["STEP050 DB2REORG", -12, "07-tunnel-mouth"],
    ["STEP050 DB2REORG", 60, "08-tunnel"], ["PIT A", 45, "09-pit"], ["STEP080 BACKUP", 30, "10-crest"], ["$HASP395 ENDED", -30, "11-finish-gantry"]]) {
    assert.ok(await jump(page, step, extra) > 0, `couldn't find ${step}`);
    if (step === "PIT A") await page.evaluate(() => { racer.L.PLAYER_X = 1.4; racer.L.SPEED = 4000; });
    await frames(page, 8);
    assert.ok(await colours(page) > 12, `${name} is nearly one colour`);
    await shot(page, name);
  }
  await page.waitForFunction(() => racer.L.GAME_MODE === 3, null, { timeout: 150000 });
  await frames(page, 20);
  await shot(page, "12-ended");
  assert.match((await hud(page)).msg, /ENDED RC=/);
}));
results.push(await visit("edit while driving", await browser.newContext(desk), async (page) => {
  await page.evaluate(() => racer.start());
  await page.waitForFunction(() => racer.L.GAME_MODE === 2, null, { timeout: 150000 });
  const slider = page.locator('#dials input[data-name="TOP-SPEED"]');
  await slider.fill("450");
  await page.waitForFunction(() => /Compiled in/.test(document.querySelector("#said").textContent), null, { timeout: 15000 });
  assert.match(await page.locator("#src textarea").inputValue(), /TOP-SPEED +COMP-1 VALUE 450\./);
  assert.ok(await L(page, "GAME_MODE") === 2, "the edit lost the race");
  await page.locator("#tabs button", { hasText: "LENS" }).click();
  const area = page.locator("#src textarea");
  const src = await area.inputValue();
  await area.fill(src.replace("VALUE 1.\n          88 SPEED-BLUR-RANGE", "VALUE 3.\n          88 SPEED-BLUR-RANGE"));
  await page.waitForFunction(() => /Compiled in/.test(document.querySelector("#said").textContent), null, { timeout: 15000 });
  await area.fill(src.replace("PERFORM SMEAR", "PERFORM SMEARS"));
  await page.waitForFunction(() => document.querySelector("#said").className === "bad", null, { timeout: 15000 });
  await shot(page, "13-broken-still-driving");
  await page.click("#share");
  await page.waitForFunction(() => /link/i.test(document.querySelector("#said").textContent), null, { timeout: 15000 });
  const link = await page.evaluate(async () => (await navigator.clipboard.readText().catch(() => "")) || location.href);
  assert.match(link, /#cut=/);
  await page.click("#undo");
  await page.waitForFunction(() => /original/.test(document.querySelector("#said").textContent), null, { timeout: 15000 });
}));
results.push(await visit("phone", await browser.newContext({ viewport: { width: 390, height: 844 }, hasTouch: true, isMobile: true }), async (page) => {
  await page.locator("#start").tap();
  await page.waitForFunction(() => racer.L.GAME_MODE === 2, null, { timeout: 150000 });
  assert.ok(await page.locator("#pad").isVisible(), "no touch buttons");
  await frames(page, 30);
  assert.ok(await L(page, "KMH_NOW") > 10, "the job doesn't move on a phone");
  if (SHOTS) await page.screenshot({ path: `${SHOTS}/14-phone.png` });
}));
await browser.close();
server.close();
if (results.some(Boolean)) process.exit(1);
