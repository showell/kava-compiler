// The host both of a race's contestants run under, the Roc's module and
// ours (benchmark_races/run_wasm_race.shale): `node --no-liftoff benchmark_races/wasm_race_host.mjs
// <module.wasm> <number> ...`. It runs the module's `_start` under
// checks/wasi_host.mjs, the repository's one WASI host, so both sides get
// the same fd_write, proc_exit, args_sizes_get and args_get, and the same
// arguments: argument 0 is RACE_ARGV0 for both (never the module's path,
// whose length differs between the two and which a runtime may walk), then
// the race's numbers.
//
// It writes what the module wrote (file 1, then file 2, as wasi_host.mjs
// keeps them) to stdout and exits with the module's exit code; a wasm trap
// that is no proc_exit is written to stderr and exits 70.
import { readFileSync } from "node:fs";
import { ran } from "../checks/wasi_host.mjs";

const RACE_ARGV0 = "race.wasm";

const [module, ...numbers] = process.argv.slice(2);
if (module === undefined) {
  process.stderr.write("usage: node --no-liftoff benchmark_races/wasm_race_host.mjs <module.wasm> <number> ...\n");
  process.exit(2);
}
const { got, crash } = await ran(readFileSync(module), [RACE_ARGV0, ...numbers]);
const ending = /\[exit ([0-9]+)\]\n$/.exec(got);
process.stdout.write(got.slice(0, ending.index));
if (crash !== "") {
  process.stderr.write(`trap: ${crash}\n`);
  process.exitCode = 70;
} else {
  process.exitCode = Number(ending[1]);
}
