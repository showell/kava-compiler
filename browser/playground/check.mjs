// check -- the playground built from OCaml (playground.ml, by
// wasm_of_ocaml), run with no browser, as roc-js-interpreter's
// js/page_check.mjs runs the Roc one.
//
//   node browser/playground/check.mjs <site-dir> <oracles-dir>
//
// <oracles-dir> is oracles/vm: its goldens.txt names each canvas sample's
// frames, keys and clicks, and programs/playground_kava_programs/ holds
// what the Roc printed for each sample, refreshed from roc-js-interpreter
// (oracles/README.md): `<name>.kava.out`, js-vm's, and `<name>.kava.log`,
// js-canvas's, the same bytes as roc-js-interpreter's
// playground_canvas_goldens/<name>.log, which its page check holds the Roc
// page to.
//
// <site-dir> is the page scripts/build_playground.shale assembled: the
// page's own ocaml_runner.js loads the VM (its loadRunner(), which
// requires wasm_of_ocaml's loader under node) and every sample runs through
// it, so the check drives the very code the page runs. check_boot.mjs
// checks the page's boot itself. It
//
// - runs each console sample (js_samples.js, `console: true`) as the page
//   does, a frame at a time until it ends or MOST_TICKS have run, and holds
//   what it printed, then `[exit <code>]`, to js-vm's output for it,
//   `<name>.kava.out`, byte for byte;
// - runs each canvas sample the page offers, at its goldens.txt line, as
//   js-canvas does (its reads answered and logged as js-canvas answers and logs them,
//   its clicks queued before their frames) and holds its lines to the
//   sample's golden log, `<name>.kava.log`, byte for byte;
// - builds the page itself, js_page.js, on a stand-in document and canvas,
//   runs every sample and calls three frames of each that has a frame loop,
//   and holds the status to what the sample must end with;
// - times the heaviest canvas sample, starfield: TIMED_FRAMES frames after
//   its start, the mean per frame.
import { readFileSync, readdirSync } from "node:fs";
import { join, resolve } from "node:path";
import { pathToFileURL } from "node:url";

const [site, oraclesDir] = process.argv.slice(2).map((p) => p && resolve(p));
if (!site || !oraclesDir) {
  console.error("usage: node browser/playground/check.mjs <site-dir> <oracles-dir>");
  process.exit(2);
}
const programsDir = join(oraclesDir, "programs", "playground_kava_programs");

let failures = 0;
const passed = [];
function fail(why) { failures++; console.error(`check: FAIL ${why}`); }

const files = new Set(readdirSync(site));
for (const f of ["index.html", "playground.bc.wasm.js", "ocaml_runner.js", "js_page.js", "js_painter.js", "js_memory.js", "js_samples.js"]) {
  if (!files.has(f)) fail(`the site holds no ${f}`);
}
if (failures > 0) process.exit(1);

const { loadRunner, transcriptOf } = await import(pathToFileURL(join(site, "ocaml_runner.js")).href);
const runner = await loadRunner();
const { SAMPLES } = await import(pathToFileURL(join(site, "js_samples.js")).href);

// ── the console samples, held to js-vm's output ─────────────────────────

// Ten seconds of the page's frames: the longest a sample's timers run.
const MOST_TICKS = 300;

function runWhole(src) {
  const lines = [];
  const sink = (line) => lines.push(line);
  let result = runner.start(src, sink);
  for (let n = 0; n < MOST_TICKS && result.ending === "frame"; n++) result = runner.frame(n / 30, sink);
  return { result, text: transcriptOf(lines, result) };
}

function firstDifference(want, got, what) {
  const a = want.split("\n");
  const b = got.split("\n");
  let i = 0;
  while (i < a.length && a[i] === b[i]) i++;
  fail(`${what}: line ${i + 1}: the oracle \`${a[i]}\`, the page \`${b[i]}\``);
}

for (const s of SAMPLES.filter((s) => s.console)) {
  const want = readFileSync(join(programsDir, `${s.name}.kava.out`), "utf8");
  const got = runWhole(s.source);
  const code = got.result.ending === "done" ? 0 : 1;
  const text = got.text + `[exit ${code}]\n`;
  if (got.result.ending === "frame" || got.result.ending === "crashed") fail(`console ${s.name}: the run ended ${got.result.ending}: ${got.result.why}`);
  else if (text !== want) firstDifference(want, text, `console ${s.name}`);
  else passed.push(`console ${s.name}`);
}

// ── the canvas samples, held to their golden logs ─────────────────────────

function recorded(src, frames, keyFrames, clicks) {
  const log = [];
  let keys = [];
  runner.input.pointer = (axis) => { log.push(`read ${axis === 0 ? "mouseX" : "mouseY"} 200`); return 200; };
  runner.input.key = (name) => {
    const down = keys.includes(name);
    log.push(`read keyIsDown ${name} ${down ? "down" : "up"}`);
    return down;
  };
  const sink = (line) => log.push(line);
  let result = runner.start(src, sink);
  for (let n = 0; n < frames && result.ending === "frame"; n++) {
    for (const [at, x, y] of clicks) {
      if (at !== n) continue;
      log.push(`click ${x} ${y}`);
      const crashed = runner.click(x, y);
      if (crashed) log.push(`crashed: ${crashed.why}`);
    }
    const t = n / 30;
    log.push(`frame ${n} ${String(t)}`);
    keys = (keyFrames[n] ?? "").split("+");
    result = runner.frame(t, sink);
  }
  if (result.ending === "faulted" || result.ending === "refused") log.push(`js: ${result.why}`);
  if (result.ending === "crashed") log.push(`crashed: ${result.why}`);
  const code = result.ending === "frame" || result.ending === "done" ? 0 : 1;
  return log.map((l) => l + "\n").join("") + `[exit ${code}]\n`;
}

// goldens.txt also names the programs compare's canvas compositions
// (fractal_tree, ticking_clock: oracles/programs-extra/PROGRAMS), which are
// no samples of the page; so each canvas sample the page offers is held at
// its line, and a line no sample has is not the page's.
const goldens = new Map();
for (const entry of readFileSync(join(oraclesDir, "goldens.txt"), "utf8").trim().split("\n")) goldens.set(entry.split(" ")[0], entry);
for (const sample of SAMPLES) {
  if (sample.console) continue;
  const name = sample.name;
  const entry = goldens.get(name);
  if (entry === undefined) { fail(`canvas ${name}: no golden names it`); continue; }
  const [, frames, keys = "", clickText = ""] = entry.split(" ");
  const clicks = clickText === "" ? [] : clickText.split(",").map((c) => c.split(":").map(Number));
  const want = readFileSync(join(programsDir, `${name}.kava.log`), "utf8");
  const got = recorded(sample.source, Number(frames), (keys === "-" ? "" : keys).split(","), clicks);
  if (got !== want) firstDifference(want, got, `canvas ${name}`);
  else passed.push(`canvas ${name}`);
}

// ── the page itself, on a stand-in document ───────────────────────────────

class Element {
  constructor(tag) {
    this.tag = tag; this.children = []; this.listeners = {}; this.textContent = ""; this.value = ""; this.className = "";
    this.scrollTop = 0; this.scrollHeight = 0; this.hidden = false;
    this.selectionStart = 0; this.selectionEnd = 0;
  }
  setSelectionRange(start, end) { this.selectionStart = start; this.selectionEnd = end; }
  appendChild(c) { this.children.push(c); return c; }
  addEventListener(kind, fn) { (this.listeners[kind] ??= []).push(fn); }
  fire(kind, event = {}) { for (const fn of this.listeners[kind] ?? []) fn(event); }
  focus() {}
  getBoundingClientRect() { return { left: 0, top: 0, width: 400, height: 400 }; }
  getContext() {
    const calls = [];
    this.calls = calls;
    const ctx = { fillStyle: "", strokeStyle: "", lineWidth: 1, font: "" };
    for (const m of ["fillRect", "beginPath", "moveTo", "lineTo", "closePath", "arc", "ellipse", "rect", "fill", "stroke", "fillText"]) {
      ctx[m] = (...args) => calls.push(`${m} ${args.join(" ")}`);
    }
    return ctx;
  }
}
globalThis.window = { JS_PAGE_CHECK: true };
globalThis.document = Object.assign(new Element("document"), { head: new Element("head"), body: new Element("body"), createElement: (t) => new Element(t) });
const pageFrames = [];
const env = { setTimeout: (f) => f(), requestAnimationFrame: (f) => pageFrames.push(f) };
const settled = () => new Promise((done) => setImmediate(done));

const pageModule = await import(pathToFileURL(join(site, "js_page.js")).href);
const page = pageModule.buildPage(runner, env);
let onPage = 0;
for (let i = 0; i < pageModule.SAMPLES.length; i++) {
  const s = pageModule.SAMPLES[i];
  page.picker.value = String(i);
  page.picker.fire("change");
  pageFrames.length = 0;
  await page.runNow();
  for (let k = 0; k < 3 && pageFrames.length > 0; k++) {
    pageFrames.shift()(1e12 + k * 1000);
    await settled();
  }
  const loops = /function frame\(|onClick\(|setTimeout\(|setInterval\(/.test(s.source);
  const want = loops ? "frame 3" : "ran to its end";
  if (page.status.textContent !== want) fail(`page ${s.title}: the status says \`${page.status.textContent}\`, not \`${want}\``);
  else if (page.output.textContent === "" && page.canvas.calls.length <= 1) fail(`page ${s.title}: printed nothing and drew nothing`);
  else onPage++;
}

// ── the heaviest canvas sample, timed ─────────────────────────────────────

const TIMED_FRAMES = 300;
{
  const starfield = SAMPLES.find((s) => s.name === "starfield");
  runner.input.pointer = () => 200;
  runner.input.key = () => false;
  let lines = 0;
  const sink = () => { lines++; };
  let result = runner.start(starfield.source, sink);
  const began = performance.now();
  let n = 0;
  for (; n < TIMED_FRAMES && result.ending === "frame"; n++) result = runner.frame(n / 30, sink);
  const ms = performance.now() - began;
  console.log(`check: starfield, ${n} frames: ${(ms / n).toFixed(3)} ms a frame, ${Math.round(lines / n)} lines a frame`);
}

for (const p of passed) console.log(`ok   ${p}`);
const total = SAMPLES.length;
if (failures > 0) { console.error(`check: ${failures} failed; ${passed.length} of ${total} samples match`); process.exit(1); }
console.log(`check: ${passed.length} of ${total} samples match (${SAMPLES.filter((s) => s.console).length} console, ${SAMPLES.filter((s) => !s.console).length} canvas); ${onPage} run on the page`);
