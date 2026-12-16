// The host a focused race's counted modules run under
// (benchmark_races/run_focused_race.shale): `node --no-liftoff
// benchmark_races/wasm_counted_host.mjs <counted.wasm> <number> ...`, a module
// commands/kava_to_counted_wasm.exe wrote. It runs `_start` as
// wasm_race_host.mjs does (checks/wasi_host.mjs, the same argument 0), writes
// what the module wrote, then a last line `counted <n>`: the module's
// exported `counted` global after the run, the instructions it executed.
// A trap, a nonzero exit or no `counted` global is written to stderr and
// exits 70.
import { readFileSync } from "node:fs";
import { ran } from "../checks/wasi_host.mjs";

const RACE_ARGV0 = "race.wasm";

const [module, ...numbers] = process.argv.slice(2);
if (module === undefined) {
  process.stderr.write("usage: node --no-liftoff benchmark_races/wasm_counted_host.mjs <counted.wasm> <number> ...\n");
  process.exit(2);
}
const { got, crash, instance } = await ran(readFileSync(module), [RACE_ARGV0, ...numbers]);
const ending = /\[exit ([0-9]+)\]\n$/.exec(got);
const counted = instance?.exports.counted;
if (crash !== "" || ending[1] !== "0" || !(counted instanceof WebAssembly.Global)) {
  process.stderr.write(`${got}trap: ${crash || "none"}; counted global: ${counted instanceof WebAssembly.Global}\n`);
  process.exit(70);
}
process.stdout.write(got.slice(0, ending.index));
process.stdout.write(`counted ${counted.value}\n`);
