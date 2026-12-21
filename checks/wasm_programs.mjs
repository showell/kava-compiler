// The wasm programs' compare, its running half (scripts/wasm_programs_compare.shale
// runs it): the folder checks/compare_wasm_programs.ml wrote. Each module in
// its manifest.txt is run by `_start` under checks/wasi_host.mjs's WASI host
// (argument 0 the Roc's plain runs' length, wasi_host.mjs's ROC_PLAIN_ARGV0,
// then the program's own, the manifest row's third field, a JSON list of
// strings); what it wrote to file 1, then file 2, then `[exit <n>]`, must
// equal its `.wasm-run` oracle byte for byte. A wasm trap that is no
// proc_exit is a difference. The oracle is kava's own frozen run (node is in
// no gate, Steve 12-21; scripts/node_sanity.shale is node's one look at a
// new program): given `take` after the folder, a run that ends by
// proc_exit and differs is written over its oracle, named, for a commit that
// moves it on purpose, and its poisoned build is held to the new run.
//
// Held pages: a program with a `.wasm-pages` beside its oracle (one number)
// has the memory's pages after its run held at or below it; one above is a
// difference.
//
// The poisoned free (the design's F7): each row's fourth field is the same
// program built with Strings_runtime's Poisoning free, whose freed blocks
// are 0xFF and never handed out again; it must print what the plain module
// prints, its oracle.
//
// Prints each difference, then
// `WASM RUNS: r of T run and match; k refused not compiled yet; d differ`
// (d counts kava's refusals, kava's bugs and the census's differences too),
// `POISONED: q of Q run and match under the poisoned free`, and exits 1 on
// any difference.
import { existsSync, readFileSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { ran, ROC_PLAIN_ARGV0 } from "./wasi_host.mjs";

// A module's run: its output, its crash and its memory's pages after the run.
const runOf = async (bytes, args) => {
  const { got, crash, instance } = await ran(bytes, args);
  return { got, crash, pages: instance ? instance.exports.memory.buffer.byteLength / 65536 : null };
};

const folder = process.argv[2];
const taking = process.argv[3] === "take";
let took = 0;
// Each program's wall time, plain and poisoned, for the slowest line.
const times = [];
const [header, ...rows] = readFileSync(join(folder, "manifest.txt"), "utf8").split("\n");
const [, total, , refused, , kavaRefused, , kavaBugs, , censusDiffer] = header.split(" ");
let matched = 0, differ = Number(kavaRefused) + Number(kavaBugs) + Number(censusDiffer);
let poisonedRuns = 0, poisonedMatched = 0, heldPagesRuns = 0, heldPagesMatched = 0;

for (const row of rows) {
  if (row === "") continue;
  const [file, oracle, argumentsJson, poisonedFile] = row.split("\t");
  const args = [ROC_PLAIN_ARGV0, ...JSON.parse(argumentsJson ?? "[]")];
  const started = performance.now();
  let expected = readFileSync(oracle, "utf8");
  const { got, crash, pages } = await runOf(readFileSync(join(folder, file)), args);
  if (taking && crash === "" && got !== expected) {
    writeFileSync(oracle, got);
    console.log(`took ${oracle}`);
    took++;
    expected = got;
  }
  if (crash === "" && got === expected) matched++;
  else {
    differ++;
    console.log(`DIFFER ${oracle}${crash ? ` (${crash})` : ""}\n--- got\n${got}--- expected\n${expected}`);
  }
  // A program may hold its pages after the run (`.wasm-pages`, one
  // number): at or below it, so a leak the program exists to show fails here.
  const pagesBound = oracle.replace(/\.wasm-run$/, ".wasm-pages");
  if (existsSync(pagesBound)) {
    heldPagesRuns++;
    const bound = Number(readFileSync(pagesBound, "utf8").trim());
    const ours = pages ?? NaN;
    if (ours <= bound) heldPagesMatched++;
    else { differ++; console.log(`DIFFER ${pagesBound}: ${ours} pages after the run, past the held ${bound}`); }
  }
  poisonedRuns++;
  const poisonedPath = join(folder, poisonedFile ?? "");
  if (!poisonedFile || !existsSync(poisonedPath)) { differ++; console.log(`DIFFER ${oracle}: no poisoned build`); continue; }
  const poisoned = await runOf(readFileSync(poisonedPath), args);
  times.push([oracle, Math.round(performance.now() - started)]);
  if (poisoned.crash === "" && poisoned.got === expected) poisonedMatched++;
  else {
    differ++;
    console.log(`DIFFER ${oracle} under the poisoned free${poisoned.crash ? ` (${poisoned.crash})` : ""}\n--- got\n${poisoned.got}--- expected\n${expected}`);
  }
}
console.log(`WASM RUNS: ${matched} of ${total} run and match; ${refused} refused not compiled yet; ${differ} differ`);
console.log(`POISONED: ${poisonedMatched} of ${poisonedRuns} run and match under the poisoned free`);
times.sort((a, b) => b[1] - a[1]);
console.log(`SLOWEST RUNS: ${times.slice(0, 5).map(([o, ms]) => `${o.replace(/^.*oracles\/wasm\/programs\//, "")} ${ms} ms`).join(", ")}`);
if (taking) console.log(`TOOK: ${took} runs written over their oracles`);
console.log(`HELD PAGES: ${heldPagesMatched} of ${heldPagesRuns} programs at or below their held pages`);
process.exit(differ === 0 ? 0 : 1);
