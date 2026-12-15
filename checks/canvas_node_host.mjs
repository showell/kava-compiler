// Hand-written. The canvas host under node, for the programs compare
// (scripts/programs_tiers.shale): it runs a canvas program's strip text
// with the host's paint functions recording each call as js-canvas's log
// writes it (vm/canvas.ml's line_of), and prints the log, then `[exit 0]`.
//
//   node checks/canvas_node_host.mjs <strip.js> <frames>
//
// It holds the drawn lines only: js-canvas's `frame <n> <t>` lines are the
// VM's clock, which this host doesn't keep, so the compare drops them from
// both logs. Timers run in the order they fall due, up to the last frame's
// time, (frames - 1) / 30 s (vm/canvas.ml's frames_per_second); a program
// with no frames runs no timer. The turtle, the pointer, the keys, `frame`
// functions, `onClick` and `onCollect` are the VM's alone: a program that
// reaches one stops here with exit 3, saying which.
import { readFileSync } from "node:fs";
import vm from "node:vm";

const [strip, framesText] = process.argv.slice(2);
const frames = Number(framesText);
const FRAMES_PER_SECOND = 30;
const lastMs = frames > 0 ? ((frames - 1) * 1000) / FRAMES_PER_SECOND : -1;
const out = [];
const words = (values) => values.map(String).join(" ");
const escaped = (text) => String(text).replaceAll("\\", "\\\\").replaceAll("\n", "\\n");

let now = 0;
let nextId = 1;
const timers = new Map();
const later = (callback, ms, every) => {
  const id = nextId++;
  timers.set(id, { callback, due: now + Math.max(0, ms), every: every ? Math.max(0, ms) : null, id });
  return id;
};
const unsupported = (name) => () => {
  process.stdout.write(`canvas_node_host: \`${name}\` is the VM's alone; this host can't run it\n`);
  process.exit(3);
};

const host = {
  console: { log: (...xs) => out.push("log " + escaped(xs.map(String).join(" "))) },
  background: (c) => out.push(`background ${c}`),
  fill: (c) => out.push(`fill ${c}`),
  noFill: () => out.push("noFill"),
  stroke: (c, w = 1) => out.push(`stroke ${words([w])} ${c}`),
  noStroke: () => out.push("noStroke"),
  line: (x1, y1, x2, y2) => out.push(`line ${words([x1, y1, x2, y2])}`),
  rect: (x, y, w, h) => out.push(`rect ${words([x, y, w, h])}`),
  circle: (x, y, r) => out.push(`circle ${words([x, y, r])}`),
  ellipse: (x, y, rx, ry) => out.push(`ellipse ${words([x, y, rx, ry])}`),
  polygon: (points) => out.push(`polygon ${words(points.flat())}`),
  text: (s, x, y, size = 16) => out.push(`text ${words([x, y, size])} ${escaped(s)}`),
  setTimeout: (callback, ms) => later(callback, ms, false),
  setInterval: (callback, ms) => later(callback, ms, true),
  clearTimeout: (id) => timers.delete(id),
  clearInterval: (id) => timers.delete(id),
};
for (const name of ["forward", "back", "turn", "penUp", "penDown", "goto", "mouseX", "mouseY", "keyIsDown", "onClick", "onCollect"]) {
  host[name] = unsupported(name);
}

const context = vm.createContext(host);
vm.runInContext(readFileSync(strip, "utf8"), context, { filename: strip });
if (typeof context.frame === "function") unsupported("frame")();

for (;;) {
  let first = null;
  for (const t of timers.values()) if (first === null || t.due < first.due || (t.due === first.due && t.id < first.id)) first = t;
  if (first === null || first.due > lastMs) break;
  now = first.due;
  if (first.every === null) timers.delete(first.id);
  else first.due = now + Math.max(first.every, 1);
  first.callback();
}
process.stdout.write(out.join("\n") + (out.length ? "\n" : "") + "[exit 0]\n");
