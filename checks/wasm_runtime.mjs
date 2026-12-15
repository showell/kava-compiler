// node's reading of the runtime's modules (scripts/wasm_runtime_compare.shale
// runs it): the folder checks/compare_wasm_runtime.ml wrote, its
// manifest.txt (tab separated) naming each module and each unit case:
//
//   module <file>                                  validated and instantiated
//   remainder <file> <export> <x>,<y>              held to node's own x % y
//   call <file> <export> <args> <stdout> <stderr> <exit>
//
// A call's args are comma separated numbers; its stdout and stderr are what
// it writes to files 1 and 2 (`\n` a line break); its exit is 0 for a
// return, or proc_exit's code. The WASI host here: fd_write writes at most
// 3 bytes a call (so write_all's loop over a short write runs), proc_exit
// throws, the argument calls answer 0. Prints each failure, then
// `validated V of M modules; ran C of K cases`, and exits 1 on any failure.
import { readFileSync } from "node:fs";
import { join } from "node:path";

const folder = process.argv[2];
const instances = new Map();
let modules = 0, validated = 0, cases = 0, ran = 0;
let memory = null;
let out = { 1: "", 2: "" };

class Exit { constructor(code) { this.code = code; } }

const wasi = {
  fd_write(fd, iovs, count, written) {
    const view = new DataView(memory.buffer);
    const address = view.getUint32(iovs, true);
    const length = view.getUint32(iovs + 4, true);
    const taken = Math.min(length, 3);
    out[fd] += new TextDecoder().decode(new Uint8Array(memory.buffer, address, taken));
    view.setUint32(written, taken, true);
    return 0;
  },
  proc_exit(code) { throw new Exit(code); },
  args_sizes_get() { return 0; },
  args_get() { return 0; },
};

const shown = (x) => (Object.is(x, -0) ? "-0" : String(x));
const unescape = (s) => s.replaceAll("\\n", "\n");

for (const line of readFileSync(join(folder, "manifest.txt"), "utf8").split("\n")) {
  if (line === "") continue;
  const [kind, file, name, argumentText, stdout, stderr, exit] = line.split("\t");
  if (kind === "module") {
    modules++;
    const bytes = readFileSync(join(folder, file));
    if (!WebAssembly.validate(bytes)) {
      let why = "";
      try { new WebAssembly.Module(bytes); } catch (e) { why = e.message; }
      console.log(`FAIL ${file}: WebAssembly.validate refused it: ${why}`);
      continue;
    }
    try {
      const { instance } = await WebAssembly.instantiate(bytes, { wasi_snapshot_preview1: wasi });
      instances.set(file, instance);
      validated++;
    } catch (e) {
      console.log(`FAIL ${file}: it validates but doesn't instantiate: ${e.message}`);
    }
    continue;
  }
  cases++;
  const instance = instances.get(file);
  if (instance === undefined) { console.log(`FAIL ${file} ${name}: its module didn't instantiate`); continue; }
  memory = instance.exports.memory;
  const args = argumentText === "" ? [] : argumentText.split(",").map(Number);
  if (kind === "remainder") {
    const got = shown(instance.exports[name](...args));
    const expected = shown(args[0] % args[1]);
    if (got === expected) ran++;
    else console.log(`FAIL ${name}(${argumentText}): got ${got}, node's % gives ${expected}`);
  } else if (kind === "call") {
    out = { 1: "", 2: "" };
    let code = 0;
    try { instance.exports[name](...args); } catch (e) {
      if (e instanceof Exit) code = e.code; else { console.log(`FAIL ${name}(${argumentText}): ${e.message}`); continue; }
    }
    const want = { 1: unescape(stdout), 2: unescape(stderr), code: Number(exit) };
    if (out[1] === want[1] && out[2] === want[2] && code === want.code) ran++;
    else console.log(`FAIL ${name}(${argumentText}): wrote ${JSON.stringify(out)} exit ${code}, expected ${JSON.stringify(want)}`);
  } else {
    console.log(`FAIL a manifest line node doesn't know: ${line}`);
  }
}
console.log(`validated ${validated} of ${modules} modules; ran ${ran} of ${cases} cases`);
process.exit(validated === modules && ran === cases ? 0 : 1);
