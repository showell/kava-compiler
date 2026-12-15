// A node .cpuprofile's wasm functions by self time, the top 15, each with its
// share of the wasm time and its milliseconds:
//
//   node benchmark_races/summarize_wasm_cpu_profile.mjs PROFILE.cpuprofile
//
// Only wasm frames count (a frame whose url ends in .wasm or starts with
// "wasm"); the host's JavaScript is left out. A wasm function with no name in
// the module's name section is `wasm-function[N]`. A port of
// roc-js-interpreter's wasm/profile_summary.mjs in its `wasm` mode.
// benchmark_races/profile_wasm_race.shale runs it, once a side.

import { readFileSync } from "node:fs";

const [path] = process.argv.slice(2);
if (path === undefined) {
  process.stderr.write("usage: node benchmark_races/summarize_wasm_cpu_profile.mjs PROFILE.cpuprofile\n");
  process.exit(2);
}
const profile = JSON.parse(readFileSync(path, "utf8"));
const self = new Map();
const by_id = new Map(profile.nodes.map((n) => [n.id, n]));
const deltas = profile.timeDeltas;
let total = 0;
let all = 0;
for (let i = 0; i < profile.samples.length; i++) {
  const node = by_id.get(profile.samples[i]);
  const dt = deltas[i] || 0;
  all += dt;
  const url = node.callFrame.url;
  if (!(url.endsWith(".wasm") || url.startsWith("wasm"))) continue;
  const name = node.callFrame.functionName || "(anonymous)";
  self.set(name, (self.get(name) || 0) + dt);
  total += dt;
}
const rows = [...self.entries()].sort((a, b) => b[1] - a[1]).slice(0, 15);
for (const [name, us] of rows) {
  console.log((100 * us / total).toFixed(1).padStart(5) + "%  " + (us / 1000).toFixed(0).padStart(6) + " ms  " + name);
}
console.log("wasm total " + (total / 1000).toFixed(0) + " ms of " + (all / 1000).toFixed(0) + " ms sampled; " + self.size + " wasm functions seen");
