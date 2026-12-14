// check_boot -- the playground page's own boot, run with no browser: what
// a visitor's browser does on load, js_page.js's `boot()` through
// ocaml_runner.js's loadRunner(), which check.mjs (JS_PAGE_CHECK) skips.
//
//   node browser/playground/check_boot.mjs <site-dir>
//
// Each case runs in a fresh node, on a stand-in document:
//
// - "node": loadRunner() requires the loader, as under node; the page must
//   be built;
// - "browser": the stand-in document has createElement, so loadRunner()
//   takes the browser's path: it adds a script element, which the stand-in
//   runs as a browser runs a classic script (no `process` in sight, its
//   `document.currentScript` set), and the loader fetches its wasm through
//   a stand-in fetch that serves it as application/octet-stream, which
//   instantiateStreaming refuses: the page must be built all the same, by
//   ocaml_runner.js's fall back to instantiate;
// - "node, broken wasm" and "browser, broken wasm": a copy of the site whose
//   wasm is not wasm: the page must say, in one paragraph, that it couldn't
//   start its VM, naming the browsers it needs and the error, and not hang.
import { spawnSync } from "node:child_process";
import { cpSync, mkdtempSync, readFileSync, readdirSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";

const BOOT_BOUND_MS = 30000;

class Element {
  constructor(tag) {
    this.tag = tag; this.children = []; this.listeners = {}; this.textContent = ""; this.value = ""; this.className = "";
    this.scrollTop = 0; this.scrollHeight = 0; this.hidden = false; this.selectionStart = 0; this.selectionEnd = 0;
  }
  setSelectionRange() {}
  appendChild(c) { this.children.push(c); if (this.onAppend) this.onAppend(c); return c; }
  addEventListener(kind, fn) { (this.listeners[kind] ??= []).push(fn); }
  removeEventListener() {}
  focus() {}
  getBoundingClientRect() { return { left: 0, top: 0, width: 400, height: 400 }; }
  getContext() {
    const ctx = { fillStyle: "", strokeStyle: "", lineWidth: 1, font: "" };
    for (const m of ["fillRect", "beginPath", "moveTo", "lineTo", "closePath", "arc", "ellipse", "rect", "fill", "stroke", "fillText"]) ctx[m] = () => {};
    return ctx;
  }
}

function all(e) { return [e, ...e.children.flatMap(all)]; }

// One case, in this process: the page booted, and what it shows.
async function child(site, mode) {
  const head = new Element("head");
  const body = new Element("body");
  globalThis.window = {};
  globalThis.document = Object.assign(new Element("document"), { head, body, currentScript: null });
  if (mode === "browser") {
    document.createElement = (t) => new Element(t);
    // The window's events, which a rejection nothing handled reaches.
    const listeners = {};
    globalThis.addEventListener = (kind, fn) => (listeners[kind] ??= []).push(fn);
    globalThis.removeEventListener = (kind, fn) => { listeners[kind] = (listeners[kind] ?? []).filter((f) => f !== fn); };
    process.on("unhandledRejection", (reason) => { for (const fn of listeners.unhandledrejection ?? []) fn({ reason }); });
    globalThis.fetch = async (url) => new Response(readFileSync(fileURLToPath(url)), { headers: { "content-type": "application/octet-stream" } });
    head.onAppend = (e) => {
      if (e.tag !== "script") return;
      setTimeout(() => {
        const code = readFileSync(fileURLToPath(e.src), "utf8");
        const kept = Object.getOwnPropertyDescriptor(globalThis, "process");
        Object.defineProperty(globalThis, "process", { configurable: true, writable: true, value: undefined });
        document.currentScript = { src: e.src };
        try { (0, eval)(code); } finally {
          document.currentScript = null;
          Object.defineProperty(globalThis, "process", kept);
        }
      });
    };
  }
  // ocaml_runner.js chooses its path as it is first imported, by whether
  // the document can make elements; js_page.js makes its own with it, so
  // the node case gets it once the runner has chosen.
  await import(pathToFileURL(join(site, "ocaml_runner.js")).href);
  document.createElement = (t) => new Element(t);
  await import(pathToFileURL(join(site, "js_page.js")).href);
  const shown = all(body);
  const failed = shown.find((e) => e.className === "load-failed");
  const built = shown.some((e) => e.tag === "select");
  console.log(JSON.stringify({ built, failed: failed ? failed.textContent : null }));
  process.exit(0);
}

const [site, mode] = process.argv.slice(2);
if (!site) { console.error("usage: node browser/playground/check_boot.mjs <site-dir>"); process.exit(2); }
if (mode) await child(resolve(site), mode);

let failures = 0;
const broken = mkdtempSync(join(tmpdir(), "playground-broken-"));
cpSync(resolve(site), broken, { recursive: true });
// The build's wasm is read-only, so each is replaced, not written over.
for (const w of readdirSync(join(broken, "playground.bc.wasm.assets"))) {
  const path = join(broken, "playground.bc.wasm.assets", w);
  rmSync(path);
  writeFileSync(path, "not wasm");
}
const cases = [
  { name: "node", site: resolve(site), mode: "node", built: true },
  { name: "browser, the wasm served as application/octet-stream", site: resolve(site), mode: "browser", built: true },
  { name: "node, broken wasm", site: broken, mode: "node", built: false },
  { name: "browser, broken wasm", site: broken, mode: "browser", built: false },
];
for (const c of cases) {
  const r = spawnSync(process.execPath, [fileURLToPath(import.meta.url), c.site, c.mode], { encoding: "utf8", timeout: BOOT_BOUND_MS });
  const last = (r.stdout ?? "").trim().split("\n").pop();
  let got = null;
  try { got = JSON.parse(last); } catch { got = null; }
  if (got === null) { failures++; console.error(`check_boot: FAIL ${c.name}: no answer (${r.error?.message ?? `exit ${r.status}`}): ${r.stderr.slice(0, 400)}`); continue; }
  if (c.built && (!got.built || got.failed !== null)) { failures++; console.error(`check_boot: FAIL ${c.name}: the page wasn't built: ${got.failed}`); continue; }
  if (!c.built && (got.built || got.failed === null || !got.failed.includes("Chrome 119+") || !/The error: .+/.test(got.failed))) {
    failures++; console.error(`check_boot: FAIL ${c.name}: the page said ${JSON.stringify(got.failed)}`); continue;
  }
  console.log(`ok   boot, ${c.name}${got.failed ? `: ${got.failed}` : ""}`);
}
rmSync(broken, { recursive: true, force: true });
if (failures > 0) process.exit(1);
console.log(`check_boot: ${cases.length} of ${cases.length} boots as they must be`);
