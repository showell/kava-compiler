// The wasm programs' compare, its running half (scripts/wasm_programs_compare.shale
// runs it): the folder checks/compare_wasm_programs.ml wrote. Each module in
// its manifest.txt is run by `_start` under checks/wasi_host.mjs's WASI host
// (argument 0 the Roc's plain runs' length, wasi_host.mjs's ROC_PLAIN_ARGV0,
// then the program's own, the manifest row's third field, a JSON list of
// strings); what it wrote to file 1, then file 2, then `[exit <n>]`, must
// equal its `.wasm-run` oracle byte for byte. A wasm trap that is no
// proc_exit is a difference.
//
// Pages (the wasm design's 2.2): a program with the Roc's `.wasm-counted`
// beside its oracle has the Roc module's pages after its run (`pages <n>`);
// ours, the memory's size once `_start` returned, is held at or below it,
// and one above is named with both figures. A program above is no
// difference: the line holds how many.
//
// Held pages: a plant with a `.wasm-pages` beside its oracle (one number)
// has the memory's pages after its run held at or below it; one above is a
// difference.
//
// The poisoned free (the design's F7): each row's fourth field is the same
// program built with Strings_runtime's Poisoning free, whose freed blocks
// are 0xFF and never handed out again; it must print what the plain module
// prints, its oracle.
//
// Prints each difference and each program above, then
// `WASM RUNS: r of T run and match; k refused not compiled yet; d differ`
// (d counts kava's refusals, kava's bugs and the census's differences too),
// `PAGES: p of P at or below Roc; m above (named)` and
// `POISONED: q of Q run and match under the poisoned free`, and exits 1 on
// any difference.
import { existsSync, readFileSync } from "node:fs";
import { join } from "node:path";
import { ran, ROC_PLAIN_ARGV0 } from "./wasi_host.mjs";

const folder = process.argv[2];
const [header, ...rows] = readFileSync(join(folder, "manifest.txt"), "utf8").split("\n");
const [, total, , refused, , kavaRefused, , kavaBugs, , censusDiffer] = header.split(" ");
let matched = 0, differ = Number(kavaRefused) + Number(kavaBugs) + Number(censusDiffer);
let pagesHeld = 0, poisonedRuns = 0, poisonedMatched = 0, heldPagesRuns = 0, heldPagesMatched = 0;
const above = [];

for (const row of rows) {
  if (row === "") continue;
  const [file, oracle, argumentsJson, poisonedFile] = row.split("\t");
  const args = [ROC_PLAIN_ARGV0, ...JSON.parse(argumentsJson ?? "[]")];
  const expected = readFileSync(oracle, "utf8");
  const { got, crash, instance } = await ran(readFileSync(join(folder, file)), args);
  if (crash === "" && got === expected) matched++;
  else {
    differ++;
    console.log(`DIFFER ${oracle}${crash ? ` (${crash})` : ""}\n--- got\n${got}--- expected\n${expected}`);
  }
  const countedOracle = oracle.replace(/\.wasm-run$/, ".wasm-counted");
  if (existsSync(countedOracle)) {
    const roc = Number(/\npages ([0-9]+)\n/.exec(readFileSync(countedOracle, "utf8"))[1]);
    const ours = instance ? instance.exports.memory.buffer.byteLength / 65536 : NaN;
    if (ours <= roc) pagesHeld++;
    else above.push({ program: oracle.replace(/\.wasm-run$/, ""), ours, roc });
  }
  // A plant of ours may hold its pages after the run (`.wasm-pages`, one
  // number): at or below it, so a leak a plant exists to show fails here.
  const pagesBound = oracle.replace(/\.wasm-run$/, ".wasm-pages");
  if (existsSync(pagesBound)) {
    heldPagesRuns++;
    const bound = Number(readFileSync(pagesBound, "utf8").trim());
    const ours = instance ? instance.exports.memory.buffer.byteLength / 65536 : NaN;
    if (ours <= bound) heldPagesMatched++;
    else { differ++; console.log(`DIFFER ${pagesBound}: ${ours} pages after the run, past the held ${bound}`); }
  }
  poisonedRuns++;
  const poisonedPath = join(folder, poisonedFile ?? "");
  if (!poisonedFile || !existsSync(poisonedPath)) { differ++; console.log(`DIFFER ${oracle}: no poisoned build`); continue; }
  const poisoned = await ran(readFileSync(poisonedPath), args);
  if (poisoned.crash === "" && poisoned.got === expected) poisonedMatched++;
  else {
    differ++;
    console.log(`DIFFER ${oracle} under the poisoned free${poisoned.crash ? ` (${poisoned.crash})` : ""}\n--- got\n${poisoned.got}--- expected\n${expected}`);
  }
}
for (const a of above) console.log(`pages above ${a.program}: ${a.ours} against the Roc's ${a.roc}`);
console.log(`WASM RUNS: ${matched} of ${total} run and match; ${refused} refused not compiled yet; ${differ} differ`);
console.log(`PAGES: ${pagesHeld} of ${pagesHeld + above.length} at or below Roc; ${above.length} above${above.length ? ` (${above.map((a) => a.program.split("/").pop()).join(", ")})` : ""}`);
console.log(`POISONED: ${poisonedMatched} of ${poisonedRuns} run and match under the poisoned free`);
console.log(`HELD PAGES: ${heldPagesMatched} of ${heldPagesRuns} plants at or below their held pages`);
process.exit(differ === 0 ? 0 : 1);
