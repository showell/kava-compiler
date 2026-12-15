// The wasm counts' compare (scripts/wasm_programs_compare.shale runs it,
// after checks/wasm_programs.mjs): the counted modules
// checks/compare_wasm_programs.ml wrote and named in counted.txt, each run
// under checks/wasi_host.mjs's host with its program's arguments. A counted
// module must print its `.wasm-run` oracle byte for byte (the counter
// changes no output), and its exported `counted` global, read after the run
// (wasm/counter.ml, Counter.roc's rule, so the counts compare), is held to
// the Roc module's `.wasm-counted`:
//
// - a program's count at or below the Roc's is held; one above is excepted
//   when oracles/wasm/count_exceptions.txt names it (the design's Q6), else
//   named with our count, the Roc's and the ratio. A row of the exceptions
//   naming no program above is stale, a difference.
// - a race's count is reported, not held (its size is small).
// - the hand count (counted.txt's `hand` rows, wasm/counted.shale ported):
//   LOOP at n trips counts exactly once + per_trip n + what printing n
//   costs (`console.log(n);`'s count less its print_main), the same on a
//   second run, and printed `n`; its uncounted module printed `n` too.
//
// Every count, ours, the Roc's and the ratio, a line a program, goes to the
// folder's counted-table.txt, for reading. It prints each difference, each program above, the race table, then
// `COUNTED: c of n at or below Roc; x excepted (named); m above (named)`
// (n the programs with a Roc count that compile; R of them all) and the hand
// count's line, and exits 1 on any difference. A program above is no
// difference: the line holds how many.
import { readFileSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { ran } from "./wasi_host.mjs";

// Argument 0 of every counted run. The Roc's counts were recorded by
// scripts/refresh_wasm_oracles.shale:475, `node host.mjs <dir>/counted.wasm`
// with <dir> its fresh_dir("scratch:", "wasm-oracles"), so the Roc's
// modules got a path like the one below as argv[0]: the scratch mount
// /tmp/claude-1000, a fresh_dir's six-character suffix, 49 bytes in all.
// The runtime walks every byte of argv[0] (wasm/arguments_runtime.ml), so
// its length is counted, and its bytes are not; a string of the same
// length makes the counts compare. No program prints argv[0].
const ROC_COUNTED_ARGV0 = "/tmp/claude-1000/wasm-oracles.XXXXXX/counted.wasm";
if (ROC_COUNTED_ARGV0.length !== 49) throw new Error("ROC_COUNTED_ARGV0 is not the Roc's 49 bytes");

const folder = process.argv[2];
const [ruleRow, ...rows] = readFileSync(join(folder, "counted.txt"), "utf8").split("\n");
const [, once, perTrip, printMain, exceptionsPath, rocCounted] = ruleRow.split("\t");
let differ = 0;
const difference = (text) => { differ++; console.log(`DIFFER ${text}`); };

// The exceptions: program -> its row.
const exceptions = new Map();
for (const line of readFileSync(exceptionsPath, "utf8").split("\n")) {
  if (line === "" || line.startsWith("#")) continue;
  const fields = line.split("\t");
  if (fields.length !== 3 || fields.some((f) => f.trim() === "")) difference(`${exceptionsPath}: not <program> <optimization> <gain>: ${JSON.stringify(line)}`);
  else exceptions.set(fields[0], { optimization: fields[1], gain: fields[2] });
}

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

const ratio = (ours, roc) => (Number(ours) / Number(roc)).toFixed(3);
let held = 0, at = 0, excepted = [], above = [], races = [], hands = [], table = [];
const seenExceptions = new Set();

for (const row of rows) {
  if (row === "") continue;
  const fields = row.split("\t");
  if (fields[0] === "hand") {
    const [, trips, loop, plain, print] = fields;
    const n = BigInt(trips);
    const printed = await counted(join(folder, print), [ROC_COUNTED_ARGV0], `${trips}\n[exit 0]\n`, `hand console.log(${trips})`);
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
  const [kind, file, program, countedOracle, runOracle, argumentsJson] = fields;
  const rocText = readFileSync(countedOracle, "utf8");
  const roc = BigInt(/^counted ([0-9]+)\n/.exec(rocText)[1]);
  const ours = await counted(join(folder, file), [ROC_COUNTED_ARGV0, ...JSON.parse(argumentsJson)], readFileSync(runOracle, "utf8"), program);
  if (ours === null) continue;
  table.push(`${program}\t${ours}\t${roc}\t${ratio(ours, roc)}\n`);
  if (kind === "race") { races.push({ program, ours, roc }); continue; }
  held++;
  if (ours <= roc) {
    at++;
    if (exceptions.has(program)) { seenExceptions.add(program); difference(`${exceptionsPath}: ${program} counts ${ours}, at or below the Roc's ${roc}: a stale exception`); }
  } else if (exceptions.has(program)) {
    seenExceptions.add(program);
    excepted.push(`${program} (${exceptions.get(program).optimization})`);
  } else above.push({ program, ours, roc });
}
for (const program of exceptions.keys())
  if (!seenExceptions.has(program)) difference(`${exceptionsPath}: ${program} names no counted program`);

writeFileSync(join(folder, "counted-table.txt"), table.join(""));
above.sort((a, b) => Number(b.ours) / Number(b.roc) - Number(a.ours) / Number(a.roc));
for (const a of above) console.log(`above ${a.program}: ${a.ours} against the Roc's ${a.roc}, ${ratio(a.ours, a.roc)}`);
for (const r of races) console.log(`race ${r.program}: ${r.ours} against the Roc's ${r.roc}, ${ratio(r.ours, r.roc)}`);
console.log(`COUNTED: ${at} of ${held} at or below Roc; ${excepted.length} excepted${excepted.length ? ` (${excepted.join(", ")})` : ""}; ${above.length} above${above.length ? ` (${above.map((a) => a.program.split("/").pop()).join(", ")})` : ""}; ${held + races.length} of ${rocCounted} Roc-counted programs compiled, ${races.length} races reported`);
console.log(`COUNTED HAND: a loop of n trips counted ${once} + ${perTrip} n, worked out by hand (the Roc's 18 + 21 n), plus the printing's, measured (${hands.join("; ")}), the same on a second run; uncounted, it printed its line alone`);
process.exit(differ === 0 ? 0 : 1);
