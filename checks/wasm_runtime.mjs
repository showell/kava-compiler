// node's reading of the runtime's modules (scripts/wasm_runtime_compare.shale
// runs it): the folder checks/compare_wasm_runtime.ml wrote, its
// manifest.txt (tab separated) naming each module and each unit case:
//
//   module <file>                                  validated and instantiated
//   remainder <file> <export> <x>,<y>              held to node's own x % y
//   call <file> <export> <args> <stdout> <stderr> <exit> [<answer>]
//   js <file> <export> <args>                      held to JavaScript's own
//   pages <file> <n>                               the memory's pages now
//
// A `js` case's expectation is computed here, by the string operation its
// export names (EXPECTED below), on the same texts: what it returns and
// what it writes. Cases run in the manifest's order, each module's state
// kept from one to the next. An address a call answers (an allocation, a
// string made) inside the texts' region fails the case.
// A call's args are comma separated: a number, `f<16 hex digits>` the
// double of those bits, `i<n>` an i64 (a BigInt),
// or `s<k>` the text TEXTS[k] boxed as a string, which is written into
// memory at TEXTS_AT, in the string layout, before each call. Its answer,
// when given, is what the call returns: a number as String() prints it, a
// string as `"<text>"/<units>`; its stdout and stderr are what
// it writes to files 1 and 2 (`\n` a line break); its exit is 0 for a
// return, or proc_exit's code. The WASI host here: fd_write writes at most
// 3 bytes a call (so write_all's loop over a short write runs), proc_exit
// throws, the argument calls answer 0. Prints each failure, then
// `validated V of M modules; ran C of K cases`, and exits 1 on any failure.
import { readFileSync } from "node:fs";
import { join } from "node:path";

const folder = process.argv[2];
const instances = new Map();
let modules = 0, validated = 0, cases = 0, ran = 0, swept = 0, sweptRight = 0;
let memory = null;
let out = { 1: [], 2: [] };

// The texts the cases name as s0, s1, ...: empty, ASCII, a 2-byte and a
// 4-byte character (a surrogate pair), U+E000, the longest (1000 bytes).
const TEXTS = ["", "abc", "é😀b", "abd", "\uE000", "😀", "ab", "abcabc", "b", "c", "x".repeat(1000), "d"];
const TEXTS_AT = 32768;
const TAG = 0xFFFAn << 48n;

// Each text laid out from TEXTS_AT, 8-aligned: its addresses.
function laidOut() {
  const view = new DataView(memory.buffer);
  const places = [];
  let at = TEXTS_AT;
  for (const text of TEXTS) {
    const bytes = new TextEncoder().encode(text);
    view.setBigUint64(at, BigInt(bytes.length), true);
    view.setBigUint64(at + 8, BigInt(text.length), true);
    new Uint8Array(memory.buffer, at + 16, bytes.length).set(bytes);
    places.push(at);
    at += 16 + Math.ceil(bytes.length / 8) * 8;
  }
  return places;
}

// Where the texts end, past TEXTS_AT.
const TEXTS_END = TEXTS.reduce((at, text) => at + 16 + Math.ceil(new TextEncoder().encode(text).length / 8) * 8, TEXTS_AT);

// An address the value names (an allocation's i32, a boxed string's), or
// null.
function addressOf(value) {
  if (typeof value === "bigint") {
    const bits = BigInt.asUintN(64, value);
    return (bits >> 48n) === 0xFFFAn ? Number(bits & 0xFFFFFFFFn) : null;
  }
  return typeof value === "number" && Number.isInteger(value) && value >= 0 ? value : null;
}

// A string answer as the manifest writes it.
const stringText = (text) => `"${text}"/${text.length}`;

// The character whose lead byte is at byte [place] of [text].
function characterAt(text, place) {
  const bytes = new TextEncoder().encode(text).slice(place);
  return [...new TextDecoder().decode(bytes)][0];
}

// Each `js` export's expectation, from its arguments (texts, an i64 0 as
// the empty text concat3 takes for none, numbers): { answer, stdout }.
const EXPECTED = {
  string_length: ([s]) => ({ answer: shown(s.length) }),
  string_equal: ([a, b]) => ({ answer: a === b ? "1" : "0" }),
  string_compare: ([a, b]) => ({ answer: a < b ? "-1" : a > b ? "1" : "0" }),
  string_concat: ([a, b]) => ({ answer: stringText(a + b) }),
  string_concat3: ([a, b, c]) => ({ answer: stringText(a + b + c) }),
  string_slice: ([s, from, to]) => ({ answer: stringText(s.slice(from, to)) }),
  string_print: ([s]) => ({ answer: "undefined", stdout: s + "\n" }),
  string_write: ([s]) => ({ answer: "undefined", stdout: s + " " }),
  string_char_code_at: ([s, index]) => ({ answer: shown(s.charCodeAt(index)) }),
  string_index_of: ([s, sought, from]) => ({ answer: shown(s.indexOf(sought, from)) }),
  string_character: ([s, place]) => ({ answer: stringText(characterAt(s, place)) }),
  // console.log writes -0 as `-0`; String(-0) is "0".
  number_print: ([x]) => ({ answer: "undefined", stdout: shown(x) + "\n" }),
  number_write: ([x]) => ({ answer: "undefined", stdout: shown(x) + " " }),
  string_number_joined: ([x, a, b]) => ({ answer: stringText(a + String(x) + b) }),
  // Its answer is the count of bytes; the case reads the text it wrote.
  number_text: ([x]) => ({ answer: `"${String(x)}"`, written: true }),
};

// Where number_text writes in its cases: just past the texts, 8-aligned,
// with GUARD_BYTES of GUARD after the most it may write (25 bytes), so a
// write past its count shows.
const WRITE_AT = Math.ceil(TEXTS_END / 8) * 8;
const MOST_WRITTEN = 25;
const GUARD = 0xA5;
const GUARD_BYTES = 8;
const WRITES_TEXT = new Set(["number_text"]);

function guarded() {
  new Uint8Array(memory.buffer, WRITE_AT, MOST_WRITTEN + GUARD_BYTES).fill(GUARD);
}

// The text number_text wrote, quoted, or why it is wrong: a count past the
// most, or a byte past its count changed.
function writtenText(count) {
  const bytes = new Uint8Array(memory.buffer, WRITE_AT, MOST_WRITTEN + GUARD_BYTES);
  if (count > MOST_WRITTEN) return `(a count of ${count})`;
  if (bytes[count] !== GUARD) return `(a byte past its ${count} changed)`;
  return `"${new TextDecoder().decode(bytes.subarray(0, count))}"`;
}

// The number sweep (the W2c review's): number_text against String(x) on
// every power of 2 and of 10 in range with its neighbours to 2 ulps, both
// signs; short digit strings at each power of 10; each biased exponent
// with fraction 0, 1, 2, max, max - 1 and 2^51; the subnormals 1 to 2000;
// the integers past 2^53 with their neighbours; and SWEEP_RANDOM bit
// patterns and a quarter as many short decimals from a fixed xorshift64
// seed. The same numbers every run, so its count is held.
const SWEEP_RANDOM = 20000;
function sweep(numberText) {
  const word = new BigUint64Array(1), float = new Float64Array(word.buffer);
  const double = (b) => { word[0] = BigInt.asUintN(64, b); return float[0]; };
  const bits = (x) => { float[0] = x; return word[0]; };
  let ran = 0, failed = 0;
  const check = (x) => {
    ran++;
    guarded();
    const got = writtenText(numberText(x, WRITE_AT));
    const want = `"${String(x)}"`;
    if (got !== want) { failed++; if (failed < 20) console.log(`FAIL sweep bits ${bits(x).toString(16)}: got ${got}, expected ${want}`); }
  };
  const near = (x) => {
    const b = bits(x);
    for (const d of [-2n, -1n, 0n, 1n, 2n]) { const y = double(b + d); if (Number.isFinite(y)) { check(y); check(-y); } }
  };
  for (let e = -1074; e <= 1023; e++) near(2 ** e);
  for (let k = -323; k <= 308; k++) near(Number("1e" + k));
  for (let k = -323; k <= 308; k++) for (const m of ["5", "25", "9.999999999999999", "1.5", "4.35", "9.5"]) near(Number(m + "e" + k));
  const fractions = [0n, 1n, 2n, (1n << 52n) - 1n, (1n << 52n) - 2n, 1n << 51n];
  for (let biased = 0n; biased <= 2046n; biased++) for (const f of fractions) check(double((biased << 52n) | f));
  for (let i = 1; i <= 2000; i++) check(double(BigInt(i)));
  for (let i = 0; i < 64; i++) near(2 ** 53 + i);
  let s = 0x9E3779B97F4A7C15n;
  const next = () => { s ^= (s << 13n) & 0xFFFFFFFFFFFFFFFFn; s ^= s >> 7n; s ^= (s << 17n) & 0xFFFFFFFFFFFFFFFFn; return s; };
  for (let i = 0; i < SWEEP_RANDOM; i++) { const x = double(next()); if (!Number.isNaN(x)) check(x); }
  for (let i = 0; i < SWEEP_RANDOM / 4; i++) {
    const r = next();
    check(Number(Number(r % 100000n) + "e" + (Number((r >> 20n) % 640n) - 330)));
  }
  return { ran, failed };
}

// A call's answer as the manifest writes it.
function answerText(value) {
  if (typeof value === "string") return value;
  if (typeof value === "bigint") {
    value = BigInt.asUintN(64, value);
    if ((value >> 48n) === 0xFFFAn) {
      const at = Number(value & 0xFFFFFFFFn);
      const view = new DataView(memory.buffer);
      const count = Number(view.getBigUint64(at, true));
      const units = Number(view.getBigUint64(at + 8, true));
      const text = new TextDecoder().decode(new Uint8Array(memory.buffer, at + 16, count));
      return `"${text}"/${units}`;
    }
    return String(BigInt.asIntN(64, value));
  }
  return shown(value);
}

class Exit { constructor(code) { this.code = code; } }

const wasi = {
  fd_write(fd, iovs, count, written) {
    const view = new DataView(memory.buffer);
    const address = view.getUint32(iovs, true);
    const length = view.getUint32(iovs + 4, true);
    const taken = Math.min(length, 3);
    out[fd].push(...new Uint8Array(memory.buffer, address, taken));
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
  const [kind, file, name, argumentText, stdout, stderr, exit, answer] = line.split("\t");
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
  if (kind === "sweep") {
    const result = sweep(instance.exports.number_text);
    swept += result.ran;
    sweptRight += result.ran - result.failed;
    if (result.failed === 0) ran++;
    continue;
  }
  if (kind === "pages") {
    const pages = memory.buffer.byteLength / 65536;
    if (String(pages) === name) ran++;
    else console.log(`FAIL ${file}: ${pages} pages, expected ${name}`);
    continue;
  }
  const places = laidOut();
  const bitsOf = (a) => new Float64Array(new BigUint64Array([BigInt("0x" + a.slice(1))]).buffer)[0];
  const argument = (a) => a.startsWith("f") ? bitsOf(a) : a.startsWith("s") ? (TAG | BigInt(places[Number(a.slice(1))])) : a.startsWith("i") ? BigInt(a.slice(1)) : Number(a);
  const args = argumentText === "" ? [] : argumentText.split(",").map(argument);
  if (WRITES_TEXT.has(name)) { args.push(WRITE_AT); guarded(); }
  if (kind === "remainder") {
    const got = shown(instance.exports[name](...args));
    const expected = shown(args[0] % args[1]);
    if (got === expected) ran++;
    else console.log(`FAIL ${name}(${argumentText}): got ${got}, node's % gives ${expected}`);
  } else if (kind === "call" || kind === "js") {
    out = { 1: [], 2: [] };
    let code = 0;
    let value;
    try { value = instance.exports[name](...args); } catch (e) {
      if (e instanceof Exit) code = e.code; else { console.log(`FAIL ${name}(${argumentText}): ${e.message}`); continue; }
    }
    const wrote = { 1: new TextDecoder().decode(new Uint8Array(out[1])), 2: new TextDecoder().decode(new Uint8Array(out[2])) };
    let want, expected;
    if (kind === "js") {
      const texts = argumentText.split(",").map((a) => a.startsWith("f") ? bitsOf(a) : a.startsWith("s") ? TEXTS[Number(a.slice(1))] : a.startsWith("i") ? "" : Number(a));
      const computed = EXPECTED[name](texts);
      want = { 1: computed.stdout ?? "", 2: "", code: 0 };
      expected = computed.answer;
      if (computed.written && code === 0) value = writtenText(value);
    } else {
      want = { 1: unescape(stdout), 2: unescape(stderr), code: Number(exit) };
      expected = answer;
    }
    const got = code === 0 && expected !== undefined ? answerText(value) : expected;
    const at = code === 0 ? addressOf(value) : null;
    if (at !== null && at >= TEXTS_AT && at < TEXTS_END && (typeof value === "bigint" || name === "allocate")) {
      console.log(`FAIL ${name}(${argumentText}): answered ${at}, inside the texts' region [${TEXTS_AT}, ${TEXTS_END})`);
      continue;
    }
    if (wrote[1] === want[1] && wrote[2] === want[2] && code === want.code && got === expected) ran++;
    else console.log(`FAIL ${name}(${argumentText}): wrote ${JSON.stringify(wrote)} exit ${code} answer ${got}, expected ${JSON.stringify(want)} answer ${expected}`);
  } else {
    console.log(`FAIL a manifest line node doesn't know: ${line}`);
  }
}
console.log(`validated ${validated} of ${modules} modules; ran ${ran} of ${cases} cases; swept ${sweptRight} of ${swept} numbers`);
process.exit(validated === modules && ran === cases && sweptRight === swept ? 0 : 1);
