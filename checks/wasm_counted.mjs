// The wasm counts' compare (scripts/wasm_programs_compare.shale runs it,
// after checks/wasm_programs.mjs): the counted modules
// checks/compare_wasm_programs.ml wrote and named in counted.txt, each run
// under checks/wasi_host.mjs's host with its program's arguments. A counted
// module must print its `.wasm-run` oracle byte for byte (the counter
// changes no output), and its exported `counted` global, read after the run
// (wasm/counter.ml), must be the program's `.wasm-counted` golden exactly,
// `counted <n>`: the instructions our module executes, our own count, so
// any change to them is a reviewed edit (Steve 12-18: "replace the Roc
// counts with our own"). A difference names the program with both counts.
//
// The hand count (counted.txt's `hand` rows, wasm/counted.shale ported):
// LOOP at n trips counts exactly once + per_trip n + what printing n costs
// (`const i: i32 = n; print_line(`${i}`);`'s count less its print_main), the same on a second
// run, and printed `n`; its uncounted module printed `n` too.
//
// It prints each difference, then `COUNTED: n programs counted as held`
// and the hand count's line, and exits 1 on any difference.
import { readFileSync } from "node:fs";
import { join } from "node:path";
import { ran, ROC_COUNTED_ARGV0 } from "./wasi_host.mjs";

// Argument 0 of every counted run has a fixed length (checks/wasi_host.mjs's
// ROC_COUNTED_ARGV0, which says why), so a count never moves with the path.

const folder = process.argv[2];
const [ruleRow, ...rows] = readFileSync(join(folder, "counted.txt"), "utf8").split("\n");
const [, once, perTrip, printMain] = ruleRow.split("\t");
let differ = 0;
const difference = (text) => { differ++; console.log(`DIFFER ${text}`); };

// A counted module's run: its count, or null after a difference.
async function counted(path, args, expected, what) {
  const { got, crash, instance } = await ran(readFileSync(path), args);
  if (crash !== "" || got !== expected) {
    difference(`${what}: the counted module printed other than expected${crash ? ` (${crash})` : ""}\n--- got\n${got}--- expected\n${expected}`);
    return null;
  }
  const global = instance.exports.counted;
  if (!(global instanceof WebAssembly.Global)) { difference(`${what}: no exported \`counted\` global`); return null; }
  return global.value;
}

let held = 0;
const hands = [];
for (const row of rows) {
  if (row === "") continue;
  const fields = row.split("\t");
  if (fields[0] === "hand") {
    const [, trips, loop, plain, print] = fields;
    const n = BigInt(trips);
    const printed = await counted(join(folder, print), [ROC_COUNTED_ARGV0], `${trips}\n[exit 0]\n`, `hand print_line of ${trips}`);
    const first = await counted(join(folder, loop), [ROC_COUNTED_ARGV0], `${trips}\n[exit 0]\n`, `hand loop of ${trips}`);
    const second = await counted(join(folder, loop), [ROC_COUNTED_ARGV0], `${trips}\n[exit 0]\n`, `hand loop of ${trips}, again`);
    const plainRun = await ran(readFileSync(join(folder, plain)), ["loop.kava"]);
    if (plainRun.got !== `${trips}\n[exit 0]\n` || plainRun.crash !== "") difference(`hand loop of ${trips}, uncounted, printed ${JSON.stringify(plainRun.got)}`);
    if ("counted" in plainRun.instance.exports) difference(`hand loop of ${trips}, uncounted, exports \`counted\``);
    if (printed === null || first === null || second === null) continue;
    const printing = printed - BigInt(printMain);
    const wanted = BigInt(once) + BigInt(perTrip) * n + printing;
    if (first !== wanted) difference(`hand loop of ${trips} counted ${first}, not ${wanted} (${once} + ${perTrip} a trip + ${printing} printing)`);
    else if (second !== first) difference(`hand loop of ${trips} counted ${second} on a second run, ${first} on the first`);
    else hands.push(`${trips}: ${wanted}, ${printing} of them printing`);
    continue;
  }
  const [file, countedGolden, runOracle, argumentsJson] = fields;
  const ours = await counted(join(folder, file), [ROC_COUNTED_ARGV0, ...JSON.parse(argumentsJson)], readFileSync(runOracle, "utf8"), countedGolden);
  if (ours === null) continue;
  const golden = readFileSync(countedGolden, "utf8");
  if (golden === `counted ${ours}\n`) held++;
  else difference(`${countedGolden}: counted ${ours}, held ${JSON.stringify(golden)}`);
}
console.log(`COUNTED: ${held} programs counted as held`);
console.log(`COUNTED HAND: a loop of n trips counted ${once} + ${perTrip} n, worked out by hand (the Roc's 18 + 21 n), plus the printing's, measured (${hands.join("; ")}), the same on a second run; uncounted, it printed its line alone`);
process.exit(differ === 0 ? 0 : 1);
