// The wasm programs' compare, its running half (scripts/wasm_programs_compare.shale
// runs it): the folder checks/compare_wasm_programs.ml wrote. Each module in
// its manifest.txt is run by `_start` under a WASI host of fd_write (files 1
// and 2) and proc_exit; what it wrote to file 1, then file 2, then
// `[exit <n>]`, must equal its `.wasm-run` oracle byte for byte. A wasm
// trap that is no proc_exit is a difference. Prints each difference, then
// `WASM RUNS: r of T run and match; k refused not compiled yet; d differ`
// (d counts kava's refusals, kava's bugs and the census's differences too), and exits 1 on any difference.
import { readFileSync } from "node:fs";
import { join } from "node:path";

class Exit { constructor(code) { this.code = code; } }

const folder = process.argv[2];
const [header, ...rows] = readFileSync(join(folder, "manifest.txt"), "utf8").split("\n");
const [, total, , refused, , kavaRefused, , kavaBugs, , censusDiffer] = header.split(" ");
let matched = 0, differ = Number(kavaRefused) + Number(kavaBugs) + Number(censusDiffer);

for (const row of rows) {
  if (row === "") continue;
  const [file, oracle] = row.split("\t");
  const expected = readFileSync(oracle, "utf8");
  const decoder = new TextDecoder();
  const written = { 1: [], 2: [] };
  let memory;
  const wasi = {
    fd_write(fd, iovs, count, wrote) {
      const view = new DataView(memory.buffer);
      let n = 0;
      for (let i = 0; i < count; i++) {
        const at = view.getUint32(iovs + 8 * i, true), len = view.getUint32(iovs + 8 * i + 4, true);
        written[fd].push(new Uint8Array(memory.buffer.slice(at, at + len)));
        n += len;
      }
      view.setUint32(wrote, n, true);
      return 0;
    },
    proc_exit(code) { throw new Exit(code); },
  };
  let code = 0, crash = "";
  try {
    const { instance } = await WebAssembly.instantiate(readFileSync(join(folder, file)), { wasi_snapshot_preview1: wasi });
    memory = instance.exports.memory;
    instance.exports._start();
  } catch (e) {
    if (e instanceof Exit) code = e.code; else crash = String(e);
  }
  const text = (fd) => written[fd].map((b) => decoder.decode(b, { stream: true })).join("");
  const got = `${text(1)}${text(2)}[exit ${code}]\n`;
  if (crash === "" && got === expected) matched++;
  else {
    differ++;
    console.log(`DIFFER ${oracle}${crash ? ` (${crash})` : ""}\n--- got\n${got}--- expected\n${expected}`);
  }
}
console.log(`WASM RUNS: ${matched} of ${total} run and match; ${refused} refused not compiled yet; ${differ} differ`);
process.exit(differ === 0 ? 0 : 1);
