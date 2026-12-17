// benchmark_races/probe_cpu_costs.mjs: runs the probes of
// probe_cpu_costs.wasm (benchmark_races/probe_cpu_costs.wat), each warmed up
// on 1000 passes, then 5 times on `iterations` passes, and prints each
// probe's nanoseconds a pass, the least of the 5 and their median:
//
//   node probe_cpu_costs.mjs probe_cpu_costs.wasm 50000000
//
// probe_cpu_costs.shale runs it, on the prod box or here.
import { readFileSync } from 'node:fs';
const m = new WebAssembly.Module(readFileSync(process.argv[2]));
const e = new WebAssembly.Instance(m, {}).exports;
const n = Number(process.argv[3]);
if (!Number.isInteger(n) || n < 1) throw new Error('probe_cpu_costs.mjs: iterations ' + process.argv[3] + ' is not a whole number of passes');
for (const name of ['plain', 'branchy', 'div32', 'div64']) {
  const d = name === 'div64' ? 7n : 7;
  e[name](1000, d);
  const times = [];
  for (let r = 0; r < 5; r++) { const t = performance.now(); e[name](n, d); times.push(performance.now() - t); }
  times.sort((a, b) => a - b);
  console.log(name, (times[0] / n * 1e6).toFixed(3), 'ns a pass (least of 5),', (times[2] / n * 1e6).toFixed(3), 'median');
}
