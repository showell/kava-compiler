// ocaml_runner -- the page's door onto the VM compiled from OCaml
// (browser/playground/playground.ml, by wasm_of_ocaml): `loadRunner()`
// loads the wasm and answers a runner with `input`, `memory`,
// `start(src, onLine)`, `frame(t, onLine)` and `click(x, y)`, the surface
// roc-js-interpreter's js/web/js_runner.js gives its page over the Roc
// wasm; `unescaped` and `transcriptOf` too.
//
// The OCaml hands each line to the host this connects (`emit`), and asks it
// for the pointer and the keys (`pointer(axis)`, 0 for x and 1 for y, and
// `key(name)`, true when down), as the Roc wasm's imports js_emit,
// js_pointer and js_key do. The lines are JsApp.roc's: an effect's, which
// goes to `onLine`; `memory collected ...` and `memory cells ...`, which
// become points of the memory timeline; and `end <how> [<why>]`, which the
// call answers as { ending, why }. A call the VM crashed in answers the
// crash's message, and the runner answers { ending: "crashed" }; `click`
// answers that too when the VM crashed in it, and null when it queued the
// click.
//
// **LOADING FAILS LOUD.** wasm_of_ocaml's loader, playground.bc.wasm.js
// beside this file, is a classic script that instantiates the wasm
// asynchronously; the OCaml exports its operations as
// `globalThis.kavaPlayground` once it has started (Js.export).
// `loadRunner()` adds the loader (a script element in a browser, a require
// under node) and waits for the export. It rejects when the script can't
// be fetched, when instantiating the wasm throws (a browser without
// Wasm-GC, say: BROWSERS_NEEDED), and when LOAD_TIMEOUT_MS pass with no
// export. A server that sends the wasm without the type application/wasm
// breaks the browser's instantiateStreaming; while the loader runs, a
// failed instantiateStreaming is tried again with WebAssembly.instantiate
// on the bytes.
//
// **THE MEMORY TIMELINE'S BYTES ARE THE JS HEAP'S.** wasm_of_ocaml's values
// live in the engine's garbage-collected heap (Wasm-GC), not in a linear
// memory, so a point's `bytes` is the JS heap in use where the engine says
// (`performance.memory` in Chrome, `process.memoryUsage()` under node), and
// null where it doesn't (Firefox, Safari).

const MOST_POINTS = 1200;
const LOADER = "playground.bc.wasm.js";
const LOAD_TIMEOUT_MS = 8000;
export const BROWSERS_NEEDED = "Chrome 119+, Firefox 120+ or Safari 18.2+";

function merged(a, b) {
  const peaks = [a.peak, b.peak].filter((p) => p !== null);
  return { ...b, collections: a.collections + b.collections, live: b.live ?? a.live, peak: peaks.length === 0 ? null : Math.max(...peaks) };
}

function thinned(points) {
  const kept = [points[0]];
  for (let i = 1; i < points.length; i += 2) kept.push(i + 1 < points.length ? merged(points[i], points[i + 1]) : points[i]);
  return kept;
}

function heapBytes() {
  const browser = globalThis.performance?.memory?.usedJSHeapSize;
  if (browser !== undefined) return browser;
  if (globalThis.process?.memoryUsage) return globalThis.process.memoryUsage().heapUsed;
  return null;
}

const isNode = Boolean(globalThis.process?.versions?.node) && !globalThis.document?.createElement;

// WebAssembly.instantiateStreaming, falling back to instantiate on the
// response's bytes when streaming refuses it (a wrong content type).
function streamingOrBytes(streaming) {
  return async (source, imports, options) => {
    const response = await source;
    const copy = response.clone();
    try {
      return await streaming(response, imports, options);
    } catch (e) {
      if (!(e instanceof TypeError)) throw e;
      return WebAssembly.instantiate(await copy.arrayBuffer(), imports, options);
    }
  };
}

// The loader added and run; settles when the OCaml has exported itself,
// or with the first error.
function loaded() {
  return new Promise((ready, failed) => {
    const streaming = WebAssembly.instantiateStreaming;
    const restore = [];
    const settle = (go, value) => {
      for (const undo of restore) undo();
      restore.length = 0;
      go(value);
    };
    const timer = setTimeout(() => settle(failed, new Error(`the VM didn't start within ${LOAD_TIMEOUT_MS / 1000} seconds`)), LOAD_TIMEOUT_MS);
    restore.push(() => clearTimeout(timer));
    exported().then((api) => settle(ready, api));
    const loadFailed = (reason) => settle(failed, reason instanceof Error ? reason : new Error(String(reason)));
    if (isNode) {
      const onRejection = (reason) => loadFailed(reason);
      globalThis.process.on("unhandledRejection", onRejection);
      restore.push(() => globalThis.process.off("unhandledRejection", onRejection));
      import("node:module")
        .then(({ createRequire }) => import("node:url").then(({ fileURLToPath }) => createRequire(import.meta.url)(fileURLToPath(new URL(LOADER, import.meta.url)))))
        .catch(loadFailed);
    } else {
      if (streaming) {
        WebAssembly.instantiateStreaming = streamingOrBytes(streaming);
        restore.push(() => { WebAssembly.instantiateStreaming = streaming; });
      }
      const onRejection = (event) => loadFailed(event.reason);
      const onError = (event) => loadFailed(event.error ?? event.message);
      globalThis.addEventListener("unhandledrejection", onRejection);
      globalThis.addEventListener("error", onError);
      restore.push(() => { globalThis.removeEventListener("unhandledrejection", onRejection); globalThis.removeEventListener("error", onError); });
      const script = document.createElement("script");
      script.src = new URL(LOADER, import.meta.url).href;
      script.onerror = () => loadFailed(new Error(`couldn't fetch ${LOADER}`));
      document.head.appendChild(script);
    }
  });
}

// The OCaml's exports, once its loader has started it.
function exported() {
  if (globalThis.kavaPlayground) return Promise.resolve(globalThis.kavaPlayground);
  return new Promise((ready) => {
    Object.defineProperty(globalThis, "kavaPlayground", {
      configurable: true,
      enumerable: true,
      get: () => undefined,
      set(api) {
        Object.defineProperty(globalThis, "kavaPlayground", { configurable: true, enumerable: true, writable: true, value: api });
        ready(api);
      },
    });
  });
}

export async function loadRunner() {
  const vm = await loaded();
  const input = { pointer: () => 200, key: () => false };
  let onLine = () => {};
  let ended = null;
  const memory = { points: [], started: 0 };
  const now = () => globalThis.performance.now();
  function sampled({ cells, inUse, peak, live }) {
    const point = { ms: now() - memory.started, cells, inUse, peak, live, collections: live === null ? 0 : 1, bytes: heapBytes() };
    memory.points.push(point);
    if (memory.points.length > MOST_POINTS) memory.points = thinned(memory.points);
  }
  vm.connect({
    emit(line) {
      if (line.startsWith("end ")) ended = line;
      else if (line.startsWith("memory ")) {
        const [kind, ...counts] = line.split(" ").slice(1);
        const [cells, a, b] = counts.map(Number);
        if (kind === "collected") sampled({ cells, inUse: b, peak: a, live: b });
        else sampled({ cells, inUse: a, peak: null, live: null });
      } else onLine(line);
    },
    pointer: (axis) => input.pointer(axis),
    key: (name) => !!input.key(name),
  });

  function call(sink, go) {
    onLine = sink;
    ended = null;
    let crash;
    try {
      crash = go();
    } catch (e) {
      crash = e.message || String(e);
    } finally {
      onLine = () => {};
    }
    if (crash !== "") return { ending: "crashed", why: `the interpreter crashed: ${crash}` };
    const m = /^end (\w+)(?: (.*))?$/s.exec(ended ?? "");
    if (!m) return { ending: "crashed", why: `the interpreter ended a call with \`${ended}\`` };
    return { ending: m[1], why: m[2] ?? "" };
  }

  return {
    input,
    memory,
    start(src, sink) {
      memory.points = [];
      memory.started = now();
      memory.points.push({ ms: 0, cells: null, inUse: null, peak: null, live: null, collections: 0, bytes: heapBytes() });
      return call(sink, () => vm.start(src));
    },
    frame(t, sink) {
      return call(sink, () => vm.frame(t));
    },
    click(px, py) {
      const crash = vm.click(px, py);
      return crash === "" ? null : { ending: "crashed", why: `the interpreter crashed: ${crash}` };
    },
  };
}

// The words of a `log` or `text` line, its `\n` and `\\` read back.
export function unescaped(words) {
  return words.replace(/\\(n|\\)/g, (_, c) => (c === "n" ? "\n" : "\\"));
}

// What console.log printed, from a run's lines, as js-vm prints it; a run
// that stopped ends with its `js: <why>` line, or a throw nothing caught
// with its `Uncaught ...` line, as js-vm's does.
export function transcriptOf(lines, result) {
  let out = "";
  for (const line of lines) if (line.startsWith("log ")) out += unescaped(line.slice(4)) + "\n";
  if (result.ending === "faulted" || result.ending === "refused") out += `js: ${result.why}\n`;
  if (result.ending === "thrown") out += `${result.why}\n`;
  return out;
}
