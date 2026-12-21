// The wasm programs' compare, its pages half (scripts/wasm_programs_compare.shale
// runs it after checks/wasm_programs.mjs): each module with exports in the
// folder's pages.txt, which checks/compare_wasm_programs.ml wrote with the
// module, its held frames' path and its export section (`p_<name>.exports`).
//
// Each module is driven as its page drives it. The call sequence is ported
// from roc-js-interpreter's canvas/campfire/wasm_convention.js and
// canvas/queens/queens_wasm.js (its twins; the Roc repository is the seed
// only): instantiate with fd_write and proc_exit alone, so a module
// importing more fails to load, as it would on the page; call `_start` once,
// with no catch, so a module whose `_start` exits fails; read `heap`; then
// each frame sets `heap` back (to its start for a frame that makes what
// later frames keep, a page's buffer once a size, and to just past that
// otherwise) and calls the exports, an integer argument as a BigInt (an
// `i64` parameter), a number as a double, an array as the boxed value an
// earlier call answered (a pin's `// export-calls-json:` line writes
// the frames as JSON, a number JSON can't write as its text, "NaN"); an answer that is an array is read in place, its
// record's length at +0 and its items' address at +16, each item a double.
//
// Each module's frames are held to its frozen `.wasm-frames` beside its
// oracle (node is in no gate, Steve 12-21): `_start`'s output, then a line a
// call, its answer and every array it was passed (the page's buffer, filled
// in place), a number as its shortest text (-0 written), an array as its
// length, the sha256 of its doubles' bytes and its first items. A call
// that prints is a difference. Given `take` after the folder, a plain
// build's frames that differ are written over the held file, named; the
// poisoned build (pages.txt's sixth field; the wasm design's F7) is held
// to the same frames. Prints each difference, then
// `EXPORTS: e of E canvas modules' boundaries equal` (from pages.txt's
// header), `FRAMES: f of F page calls equal to their held frames` and
// `POISONED FRAMES: ...`, and exits 1 on any difference.
import { createHash } from "node:crypto";
import { existsSync, readFileSync, writeFileSync } from "node:fs";
import { join } from "node:path";

// The canvas pages' calls, by the MANIFEST's canvas-module name: frames of
// [export, arguments, fill?, trap?], an argument {ref: [frame, call]} an earlier
// call's answer. A frame with `keep` starts the heap from `_start`'s mark,
// and its answers stay for every later frame; the exports its calls name
// must be the keep set the module was compiled with (pages.txt's seventh
// field: the page contract lets those alone grow what the page passes).
const at = (frame, call) => ({ ref: [frame, call] });
// A scene's page: kava_page_check.mjs's times at 320 by 180; then, since a
// scene may keep state across frames (corner's HELD and NEXT, the picture a
// stinger holds and the next one filled a slice a frame), a dense sweep
// through the stinger window (31 to 34 s, every 0.25) at 160 by 90, and a
// resize to 96 by 54 and back inside it, a new buffer each time; last the
// program's own 1 by 1.
function scene() {
  const frames = [];
  const sized = (w, h, times) => {
    const made = frames.length;
    frames.push({ keep: true, calls: [["buffer", [w, h]]] });
    for (const t of times) frames.push({ calls: [["draw", [t, at(made, 0), w, h]]] });
  };
  const sweep = [];
  for (let t = 31; t <= 34; t += 0.25) sweep.push(t);
  sized(320, 180, [0, 12, 33.3]);
  sized(160, 90, sweep);
  sized(96, 54, [32, 32.5, 33]);
  sized(160, 90, [33.25, 33.5, 33.75]);
  sized(1, 1, [0]);
  return frames;
}
// The raster's stream: each polygon as k, r, g, b, a, add, then its k
// coordinates (canvas/campfire/raster_wasm.kava's), over 32 by 24.
const STREAM = [
  8, 255, 0, 0, 1, 0, 2, 2, 20, 3, 18, 15, 4, 12,
  6, 0, 128, 255, 0.5, 0, 10.5, 1.25, 30, 20, 1, 22.75,
  8, 200, 100, 50, 0.5, 1, -5, 5, 40, 5, 40, 10, -5, 10,
];
function raster() {
  return [
    { keep: true, calls: [["buffer", [32, 24]]] },
    { calls: [["input", [STREAM.length], STREAM], ["render", [at(1, 0), at(0, 0), 32, 24]]] },
    { calls: [["input", [0]], ["render", [at(2, 0), at(0, 0), 32, 24]]] },
  ];
}
// queens_wasm_check.mjs's times.
const QUEENS_TIMES = [0, 2, 5, 9, 14, 21, 30, 38, 41, 44, 47, 52, 58, 66, 70, 75, 90, 110, 130, 170, 175.5, 200];
function queens() {
  return [{ calls: [["plan_numbers", []]] }, ...QUEENS_TIMES.map((t) => ({ calls: [["state_numbers", [t]]] }))];
}
const PAGES = { campfire_page: scene, corner_page: scene, campfire_raster: raster, queens_page: queens };

// The page's half of the keep set: a keep export may grow the array it is
// passed (Lower_exports' contract), so a page hands it one only in a keep
// frame. A frame without `keep` calling a keep export with an earlier
// answer is the first such call, `frame f name`; else null. A keep export
// handed no array (exports-arrays' `made`) may run in any frame: what it
// makes is that frame's own.
function keepHandedLater(frames, keep) {
  for (const [f, frame] of frames.entries()) {
    if (frame.keep) continue;
    for (const [fn, args] of frame.calls) if (keep.has(fn) && args.some((a) => a !== null && typeof a === "object" && a.ref)) return `frame ${f} ${fn}`;
  }
  return null;
}
// Its pins, read before any module: the review's lie (a later frame
// handing the keep export `grown` the page's buffer) refused, beside
// exports-arrays' own calls, whose later frames call `made` handing it
// nothing, kept.
const KEEP_PINS = [
  ["a later frame handing a keep export the page's array", [{ keep: true, calls: [["made", [3]], ["grown", [at(0, 0), 1]]] }, { calls: [["grown", [at(0, 0), 200]], ["churn", [60]], ["total", [at(0, 0)]]] }], "frame 1 grown"],
  ["near miss: exports-arrays' calls, a keep export handed nothing later", [{"keep": true, "calls": [["made", [3]], ["grown", [{"ref": [0, 0]}, 100]]]}, {"calls": [["total", [{"ref": [0, 0]}]]]}, {"calls": [["churn", [5]]]}, {"calls": [["churn", [9]]]}, {"calls": [["churn", [40]]]}, {"calls": [["churn", [40]]]}, {"calls": [["churn", [7]]]}, {"calls": [["made", [6]]]}, {"calls": [["total", [{"ref": [0, 0]}]]]}], null],
];

class Exit { constructor(code) { this.code = code; } }

const folder = process.argv[2];
const taking = process.argv[3] === "take";
let took = 0;
const [header, ...rows] = readFileSync(join(folder, "pages.txt"), "utf8").split("\n");
const [, exportsEqual, , exportsTotal, , differHeld] = header.split(" ");
let differ = Number(differHeld);
for (const [what, frames, expected] of KEEP_PINS) {
  const got = keepHandedLater(frames, new Set(["made", "grown"]));
  if (got !== expected) { differ++; console.log(`DIFFER the keep rule's pin, ${what}: read ${got}, not ${expected}`); }
}

// `name func (i64 f64) -> (f64)` lines: each function's parameter and result types.
function signatures(text) {
  const out = {};
  for (const line of text.split("\n")) {
    const m = /^(\S+) func \(([a-z0-9 ]*)\) -> \(([a-z0-9 ]*)\)$/.exec(line);
    if (m) out[m[1]] = { parameters: m[2].split(" ").filter(Boolean), results: m[3].split(" ").filter(Boolean) };
  }
  return out;
}

const shown = (v) => Array.isArray(v) ? `[${v.length} items${v.length <= 12 ? ": " + v.join(", ") : ""}]` : String(Object.is(v, -0) ? "-0" : v);

const plain = { calls: 0, matched: 0 }, poisoned = { calls: 0, matched: 0 };
// A driven module's outcome, counted on [tally] and its lines printed.
function told(out, tally) {
  tally.calls += out.calls;
  tally.matched += out.matched;
  differ += out.differ;
  for (const line of out.lines) console.log(line);
}

for (const row of rows) {
  if (row === "") continue;
  const [name, moduleFile, framesFile, callsJson, poisonedFile, keepHeld] = row.split("\t");
  const frames = callsJson === "-" ? PAGES[name]?.() : JSON.parse(callsJson);
  if (!frames) { differ++; console.log(`DIFFER ${name}: no page calls for it`); continue; }
  const keepCalled = [...new Set(frames.filter((f) => f.keep).flatMap((f) => f.calls.map((c) => c[0])))].sort().join(",");
  const keepCompiled = keepHeld.split(",").filter(Boolean).sort().join(",");
  if (keepCalled !== keepCompiled) { differ++; console.log(`DIFFER ${name}: its keep frames call ${keepCalled || "none"}, and it was compiled keeping ${keepCompiled || "none"}`); }
  const handedLater = keepHandedLater(frames, new Set(keepHeld.split(",").filter(Boolean)));
  if (handedLater) { differ++; console.log(`DIFFER ${name}: ${handedLater} hands a keep export an array outside a keep frame; a keep export may grow it, so the page may hand it one only in the frame whose memory it keeps`); }
  const types = signatures(readFileSync(join(folder, moduleFile.replace(/\.wasm$/, ".exports")), "utf8"));
  const held = existsSync(framesFile) ? readFileSync(framesFile, "utf8") : "";
  const ran = await drive({ name, moduleFile, frames, types });
  if (taking && ran.ok && ran.text !== held) {
    writeFileSync(framesFile, ran.text);
    console.log(`took ${framesFile}`);
    took++;
  }
  told(heldTo(name, ran, taking && ran.ok ? ran.text : held, framesFile), plain);
  // Its poisoned build (the wasm design's F7), driven the same: a module
  // with exports frees nothing, so no call may differ.
  const poisonedRan = await drive({ name: `${name} poisoned`, moduleFile: poisonedFile, frames, types });
  told(heldTo(`${name} poisoned`, poisonedRan, taking && ran.ok ? ran.text : held, framesFile), poisoned);
}

// A driven module's frames against the held text: each line equal is a call
// matched; the first lines that differ are printed.
function heldTo(name, ran, held, framesFile) {
  const out = { calls: ran.calls, matched: 0, differ: ran.problems.length, lines: ran.problems.map((p) => `DIFFER ${name}: ${p}`) };
  if (held === "") { out.differ++; out.lines.push(`DIFFER ${name}: no held frames ${framesFile} (take=1 writes them)`); return out; }
  const got = ran.text.split("\n"), want = held.split("\n");
  let shown = 0;
  for (let i = 0; i < Math.max(got.length, want.length); i++) {
    if (got[i] === want[i]) { if (i < ran.calls) out.matched++; continue; }
    out.differ++;
    if (shown++ < 4) out.lines.push(`DIFFER ${name} (${framesFile}) line ${i + 1}:\n  got  ${got[i] ?? "(none)"}\n  held ${want[i] ?? "(none)"}`);
  }
  return out;
}

// One module driven as its page drives it: its frames' text, a line for
// `_start` and a line a call; its calls; and its problems, a load that
// fails, a call that exits, prints or traps where no trap is expected. [ok]
// when it has none, so its text may be taken.
async function drive({ name, moduleFile, frames, types }) {
  const lines = [], problems = [];
  let calls = 0;
  let memory, said = "";
  const decoder = new TextDecoder();
  const wasi = {
    fd_write(fd, iovs, count, wrote) {
      const view = new DataView(memory.buffer);
      let n = 0;
      for (let i = 0; i < count; i++) {
        const p = view.getUint32(iovs + 8 * i, true), len = view.getUint32(iovs + 8 * i + 4, true);
        said += decoder.decode(new Uint8Array(memory.buffer, p, len));
        n += len;
      }
      view.setUint32(wrote, n, true);
      return 0;
    },
    proc_exit(code) { throw new Exit(code); },
  };
  const done = () => ({ text: lines.join("\n") + "\n", calls, problems, ok: problems.length === 0 });
  let e;
  try {
    ({ instance: { exports: e } } = await WebAssembly.instantiate(readFileSync(join(folder, moduleFile)), { wasi_snapshot_preview1: wasi }));
    memory = e.memory;
  } catch (error) {
    problems.push(`the module doesn't load with a page's two imports (${error})`);
    return done();
  }
  calls++;
  try {
    e._start();
    lines.push(`_start printed ${JSON.stringify(said)}`);
  } catch (error) {
    problems.push(`_start: ${error instanceof Exit ? `it exited ${error.code}; a page's _start must return` : error}${said ? "\n" + said : ""}`);
    return done();
  }
  const start = e.heap.value;
  let base = start;
  const items = (boxed) => {
    const record = Number(BigInt.asUintN(64, boxed) & 0xffffffffn);
    const view = new DataView(memory.buffer);
    const length = Number(view.getBigUint64(record, true));
    return new Float64Array(memory.buffer, view.getUint32(record + 16, true), length);
  };
  const answers = [];
  frames.forEach((frame, f) => {
    answers.push([]);
    e.heap.value = frame.keep ? start : base;
    frame.calls.forEach(([fn, args, fill, trap], c) => {
      calls++;
      const where = `frame ${f} ${fn}(${args.map((a) => a.ref ? `<frame ${a.ref[0]} call ${a.ref[1]}>` : shown(a)).join(", ")})`;
      const type = types[fn];
      if (!type) { problems.push(`${where}: no such export`); lines.push(`${where}: no such export`); return; }
      // A string argument is a number JSON can't write ("NaN", "Infinity").
      const value = (a) => typeof a === "string" ? Number(a) : a;
      const wasmArgs = args.map((a, i) => a.ref ? answers[a.ref[0]][a.ref[1]] : type.parameters[i] === "i64" ? BigInt(a) : value(a));
      said = "";
      // A call a pin expects to trap (its fourth item, the trap's text):
      // the module exits 1 having printed it.
      if (trap) {
        try { e[fn](...wasmArgs); } catch (error) {
          if (error instanceof Exit && error.code === 1 && said === trap + "\n") { lines.push(`${where}: traps ${JSON.stringify(trap)}`); return; }
          problems.push(`${where}: ${error instanceof Exit ? `exited ${error.code} printing ${JSON.stringify(said)}` : error}, not the trap ${JSON.stringify(trap)}`); return;
        }
        problems.push(`${where}: returned, not the trap ${JSON.stringify(trap)}`); return;
      }
      let got;
      try { got = e[fn](...wasmArgs); } catch (error) {
        problems.push(`${where}: ${error instanceof Exit ? `exited ${error.code}: ${said}` : error}`); return;
      }
      answers[f][c] = got;
      if (fill) items(got).set(fill);
      const read = (v) => type.results[0] === "i64" ? items(v) : v;
      const parts = [`${where}: ${held(read(got))}`];
      args.forEach((a, i) => { if (a.ref) parts.push(`argument ${i} ${held(items(wasmArgs[i]))}`); });
      lines.push(parts.join("; "));
      if (said !== "") problems.push(`${where}: it printed ${JSON.stringify(said)}`);
    });
    if (frame.keep) base = e.heap.value;
  });
  return done();
}

// A value as the held frames write it: a number its shortest text (-0
// written), an array its length, the sha256 of its doubles' bytes and its
// first 8 items.
function held(v) {
  if (!(v instanceof Float64Array)) return shown(v);
  const digest = createHash("sha256").update(new Uint8Array(v.buffer, v.byteOffset, v.byteLength)).digest("hex").slice(0, 16);
  return `[${v.length} items, sha256 ${digest}: ${Array.from(v.subarray(0, 8), (x) => shown(x)).join(", ")}${v.length > 8 ? ", ..." : ""}]`;
}

if (taking) console.log(`TOOK: ${took} frames written over their held files`);
console.log(`EXPORTS: ${exportsEqual} of ${exportsTotal} canvas modules' boundaries equal`);
console.log(`FRAMES: ${plain.matched} of ${plain.calls} page calls equal to their held frames`);
console.log(`POISONED FRAMES: ${poisoned.matched} of ${poisoned.calls} page calls under the poisoned free equal to their held frames`);
process.exit(differ === 0 && exportsEqual === exportsTotal ? 0 : 1);
