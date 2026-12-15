// The WASI host the wasm compares run a compiled kava module under
// (checks/wasm_programs.mjs, checks/wasm_counted.mjs): fd_write (files 1
// and 2), proc_exit, args_sizes_get and args_get. `ran(bytes, argv)` runs
// the module's `_start` with `argv` (strings; argument 0 the program's file
// name) and gives what it wrote to file 1, then file 2, then
// `[exit <n>]`, as `got`; `crash`, a wasm trap that is no proc_exit ("" if
// none); and `instance`, to read its exports after the run.
class Exit { constructor(code) { this.code = code; } }

// Argument 0 of the Roc's own runs, by length. scripts/refresh_wasm_oracles.shale
// ran each Roc module as `node host.mjs <dir>/module.wasm` (its pages read
// then) and `node host.mjs <dir>/counted.wasm` (its count), <dir> its
// fresh_dir("scratch:", "wasm-oracles"): the scratch mount
// /tmp/claude-1000, a fresh_dir's six-character suffix. The runtime walks
// every byte of argv[0] and keeps it on the heap (wasm/arguments_runtime.ml),
// so its length moves both the count and the heap, and its bytes don't; a
// string of the same length makes our runs compare to the Roc's. No
// program prints argv[0] or argv[1].
export const ROC_PLAIN_ARGV0 = "/tmp/claude-1000/wasm-oracles.XXXXXX/module.wasm";
export const ROC_COUNTED_ARGV0 = "/tmp/claude-1000/wasm-oracles.XXXXXX/counted.wasm";
if (ROC_PLAIN_ARGV0.length !== 48) throw new Error("ROC_PLAIN_ARGV0 is not the Roc's 48 bytes");
if (ROC_COUNTED_ARGV0.length !== 49) throw new Error("ROC_COUNTED_ARGV0 is not the Roc's 49 bytes");

export async function ran(bytes, args) {
  const encoder = new TextEncoder();
  const argv = args.map((a) => encoder.encode(a + "\0"));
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
    args_sizes_get(countAt, bytesAt) {
      const view = new DataView(memory.buffer);
      view.setUint32(countAt, argv.length, true);
      view.setUint32(bytesAt, argv.reduce((n, a) => n + a.length, 0), true);
      return 0;
    },
    args_get(pointersAt, bytesAt) {
      const view = new DataView(memory.buffer);
      const bytes = new Uint8Array(memory.buffer);
      let at = bytesAt;
      argv.forEach((a, i) => {
        view.setUint32(pointersAt + 4 * i, at, true);
        bytes.set(a, at);
        at += a.length;
      });
      return 0;
    },
  };
  let code = 0, crash = "", instance;
  try {
    ({ instance } = await WebAssembly.instantiate(bytes, { wasi_snapshot_preview1: wasi }));
    memory = instance.exports.memory;
    instance.exports._start();
  } catch (e) {
    if (e instanceof Exit) code = e.code; else crash = String(e);
  }
  const text = (fd) => written[fd].map((b) => decoder.decode(b, { stream: true })).join("");
  return { got: `${text(1)}${text(2)}[exit ${code}]\n`, crash, instance };
}
