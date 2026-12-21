// Kept runs, for the wasm programs' compare (scripts/wasm_programs_compare.shale):
// a module's run is a function of its bytes, what it is handed, node's
// version and the code that runs it, so each is kept under that key in
// _build/run-cache/<name>/ and runs again only when its key moves (Steve
// 12-21: "We are never changing node, so it's senseless to keep running
// node to produce the same results"). The code in the key is every .mjs
// in this folder, broader than any one run reads, so an edit to the host
// can't leave a stale run kept. A kept run no key of this run names is
// removed by prune(). The caller still holds every run to its oracle.
import { createHash } from "node:crypto";
import { existsSync, mkdirSync, readFileSync, readdirSync, rmSync, writeFileSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";

const here = dirname(fileURLToPath(import.meta.url));
const code = createHash("sha256").update(process.version);
for (const f of readdirSync(here).filter((f) => f.endsWith(".mjs")).sort()) code.update(f).update(readFileSync(join(here, f)));
const codeKey = code.digest("hex");

export function runCache(name) {
  const dir = join("_build", "run-cache", name);
  mkdirSync(dir, { recursive: true });
  const used = new Set();
  const stats = { ran: 0, kept: 0 };
  return {
    stats,
    // The value `compute` answers for the key `parts` (strings or bytes),
    // kept as JSON.
    async get(parts, compute) {
      const h = createHash("sha256").update(codeKey);
      for (const p of parts) h.update(String(p.length)).update(":").update(p);
      const file = h.digest("hex") + ".json";
      used.add(file);
      const at = join(dir, file);
      if (existsSync(at)) { stats.kept++; return JSON.parse(readFileSync(at, "utf8")); }
      const value = await compute();
      writeFileSync(at, JSON.stringify(value));
      stats.ran++;
      return value;
    },
    prune() { for (const f of readdirSync(dir)) if (!used.has(f)) rmSync(join(dir, f)); },
    said() { return `${stats.ran} run, ${stats.kept} kept (${dir})`; },
  };
}
