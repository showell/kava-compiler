// node's reading of the wasm encoder's modules (scripts/wasm_validate.shale
// runs it): the folder checks/wasm_validate.ml wrote, its manifest.txt
// naming each module and each call. Each module must pass
// WebAssembly.validate and instantiate (a `validate` line's only
// validate); each call's answer, as String()
// prints it, must be the manifest's. The host's imports: env.twice doubles,
// env.seven answers 7. No flag is needed: every feature the encoder writes
// (bulk memory's memory.copy, the saturating truncations) is in node's
// default wasm. Prints each failure, then
// `validated V of M modules; ran C of K calls`, and exits 1 on any failure.
import { readFileSync } from "node:fs";
import { join } from "node:path";

const folder = process.argv[2];
const imports = { env: { twice: (x) => 2 * x, seven: () => 7 } };
const instances = new Map();
let modules = 0;
let validated = 0;
let calls = 0;
let ran = 0;

for (const line of readFileSync(join(folder, "manifest.txt"), "utf8").split("\n")) {
  if (line === "") continue;
  const [kind, file, exportName, argumentText, expected] = line.split("\t");
  if (kind === "validate") {
    modules++;
    if (WebAssembly.validate(readFileSync(join(folder, file)))) validated++;
    else console.log(`FAIL ${file}: WebAssembly.validate refused it`);
  } else if (kind === "module") {
    modules++;
    const bytes = readFileSync(join(folder, file));
    if (!WebAssembly.validate(bytes)) {
      let why = "";
      try { new WebAssembly.Module(bytes); } catch (e) { why = e.message; }
      console.log(`FAIL ${file}: WebAssembly.validate refused it: ${why}`);
      continue;
    }
    try {
      const { instance } = await WebAssembly.instantiate(bytes, imports);
      instances.set(file, instance);
      validated++;
    } catch (e) {
      console.log(`FAIL ${file}: it validates but doesn't instantiate: ${e.message}`);
    }
  } else if (kind === "call") {
    calls++;
    const instance = instances.get(file);
    if (instance === undefined) {
      console.log(`FAIL ${file} ${exportName}: its module didn't instantiate`);
      continue;
    }
    const args = argumentText === "" ? [] : argumentText.split(",").map(Number);
    try {
      const got = String(instance.exports[exportName](...args));
      if (got === expected) ran++;
      else console.log(`FAIL ${file} ${exportName}(${argumentText}): got ${got}, expected ${expected}`);
    } catch (e) {
      console.log(`FAIL ${file} ${exportName}(${argumentText}): ${e.message}`);
    }
  } else {
    console.log(`FAIL manifest line: ${line}`);
    calls++;
  }
}

console.log(`validated ${validated} of ${modules} modules; ran ${ran} of ${calls} calls`);
if (validated !== modules || ran !== calls || modules === 0) process.exit(1);
