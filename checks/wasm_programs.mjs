// The wasm programs' compare, its running half (scripts/wasm_programs_compare.shale
// runs it): the folder checks/compare_wasm_programs.ml wrote. Each module in
// its manifest.txt is run by `_start` under checks/wasi_host.mjs's WASI host
// (argument 0 the program's file name, then the program's own, the manifest
// row's third field, a JSON list of strings); what it wrote to file 1, then
// file 2, then `[exit <n>]`, must equal its `.wasm-run` oracle byte for byte.
// A wasm trap that is no proc_exit is a difference. Prints each difference, then
// `WASM RUNS: r of T run and match; k refused not compiled yet; d differ`
// (d counts kava's refusals, kava's bugs and the census's differences too), and exits 1 on any difference.
import { readFileSync } from "node:fs";
import { join } from "node:path";
import { ran } from "./wasi_host.mjs";

const folder = process.argv[2];
const [header, ...rows] = readFileSync(join(folder, "manifest.txt"), "utf8").split("\n");
const [, total, , refused, , kavaRefused, , kavaBugs, , censusDiffer] = header.split(" ");
let matched = 0, differ = Number(kavaRefused) + Number(kavaBugs) + Number(censusDiffer);

for (const row of rows) {
  if (row === "") continue;
  const [file, oracle, argumentsJson] = row.split("\t");
  // Argument 0, which the runtime gives as argv[0] and argv[1]: the program's file name.
  const program = oracle.split("/").pop().replace(/\.wasm-run$/, "");
  const expected = readFileSync(oracle, "utf8");
  const { got, crash } = await ran(readFileSync(join(folder, file)), [program, ...JSON.parse(argumentsJson ?? "[]")]);
  if (crash === "" && got === expected) matched++;
  else {
    differ++;
    console.log(`DIFFER ${oracle}${crash ? ` (${crash})` : ""}\n--- got\n${got}--- expected\n${expected}`);
  }
}
console.log(`WASM RUNS: ${matched} of ${total} run and match; ${refused} refused not compiled yet; ${differ} differ`);
process.exit(differ === 0 ? 0 : 1);
