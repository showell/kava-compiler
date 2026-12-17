// node's reading of the runtime's modules (scripts/wasm_runtime_compare.shale
// runs it): the folder checks/compare_wasm_runtime.ml wrote, its
// manifest.txt (tab separated) naming each module and each unit case:
//
//   module <file>                                  validated and instantiated
//   remainder <file> <export> <x>,<y>              held to node's own x % y
//   call <file> <export> <args> <stdout> <stderr> <exit> [<answer>]
//   js <file> <export> <args>                      held to JavaScript's own
//   pages <file> <n>                               the memory's pages now
//   sweep <file>                                   number_text over the generated numbers (sweep)
//   heap <file> <0|1>                              the arrays' and objects' scenario (heapScenario), the module keeping or freeing
//   arguments <file>                               process.argv and Number of text (argumentsScenario)
//   counts <file> <0|1>,<heap start>,<scratch>     the string counts (countsScenario), the free listing or poisoning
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
// return, proc_exit's code, or `trap` for a wasm trap (a RuntimeError). The WASI host here: fd_write writes at most
// 3 bytes a call (so write_all's loop over a short write runs), proc_exit
// throws, and args_sizes_get and args_get hand over ARGS. A sweep, a heap
// and an arguments case each count as one case, their numbers and steps
// counted apart. Prints each failure, then `validated V of M modules; ran
// C of K cases; swept N of N numbers; stepped S of S heap steps`, and
// exits 1 on any failure.
import { readFileSync } from "node:fs";
import { join } from "node:path";

const folder = process.argv[2];
const instances = new Map();
let modules = 0, validated = 0, cases = 0, ran = 0, swept = 0, sweptRight = 0, stepped = 0, steppedRight = 0;

// The arguments the WASI host hands over: the module's path, an empty one,
// and one past ASCII.
const ARGS = ["runtime.wasm", "", "é😀 x"];
let memory = null;
let out = { 1: [], 2: [] };

// The texts the cases name as s0, s1, ...: empty, ASCII, a 2-byte and a
// 4-byte character (a surrogate pair), U+E000, the longest (1000 bytes).
const TEXTS = ["", "abc", "é😀b", "abd", "\uE000", "😀", "ab", "abcabc", "b", "c", "x".repeat(1000), "d",
  "  42 ", "-0", "+7", "0", "123456789012345", "\t\n 9\r", "-123456789012345", "007",
  "1234567890123456", "1.5", "+", "abc", "\u00A07",
  // A Map's hash's texts (checks/compare_wasm_runtime.ml's map_hash_cases):
  // 0 to 40 bytes, a zero byte at every seventh place from the fourth, then
  // past ASCII, two keys city makes and 100 bytes.
  ...Array.from({ length: 41 }, (_, n) => Array.from({ length: n }, (_, i) => (i % 7 === 3 ? "\0" : String.fromCharCode(97 + ((i * 5) % 26)))).join("")),
  "é ü 🙂", "日本語のキー", "key59", "corner 12,7", "x".repeat(100)];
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
const WRITE_AT = Math.ceil(TEXTS_END / 8) * 8 + 8;
const MOST_WRITTEN = 25;
const GUARD = 0xA5;
const GUARD_BYTES = 8;
const WRITES_TEXT = new Set(["number_text"]);

function guarded() {
  new Uint8Array(memory.buffer, WRITE_AT - GUARD_BYTES, GUARD_BYTES + MOST_WRITTEN + GUARD_BYTES).fill(GUARD);
}

// The text number_text wrote, quoted, or why it is wrong: a count past the
// most, or a byte past its count changed.
function writtenText(count) {
  const bytes = new Uint8Array(memory.buffer, WRITE_AT, MOST_WRITTEN + GUARD_BYTES);
  if (count > MOST_WRITTEN) return `(a count of ${count})`;
  for (let k = count; k < MOST_WRITTEN + GUARD_BYTES; k++) if (bytes[k] !== GUARD) return `(a byte past its ${count} changed, at ${k})`;
  const below = new Uint8Array(memory.buffer, WRITE_AT - GUARD_BYTES, GUARD_BYTES);
  if (!below.every((b) => b === GUARD)) return "(a byte below its start changed)";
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

// A scenario's checker: each step's expectation is JavaScript's own (a
// mirror array, String.join, Number) or the layout's facts.
function checker(what) {
  const state = { ran: 0, failed: 0 };
  state.check = (ok, step) => {
    state.ran++;
    if (!ok) { state.failed++; if (state.failed < 20) console.log(`FAIL ${what}: ${step}`); }
  };
  state.traps = (f, step) => {
    let trapped = false;
    try { f(); } catch (e) { trapped = e instanceof WebAssembly.RuntimeError; }
    state.check(trapped, `${step} should trap`);
  };
  return state;
}

const recordOf = (boxed) => Number(BigInt.asUintN(64, boxed) & 0xFFFFFFFFn);
const word = (at) => new DataView(memory.buffer).getBigUint64(at, true);
const word32 = (at) => new DataView(memory.buffer).getUint32(at, true);
const codeAt = (block) => Number(word(block) >> 48n);
const askedAt = (block) => Number(word(block) & 0x7FFFFFFFFFFFn);
const isPowerOfTwo = (n) => n > 0 && (n & (n - 1)) === 0;
const stringOf = (boxed) => {
  const at = recordOf(boxed);
  return new TextDecoder().decode(new Uint8Array(memory.buffer, at + 16, word32(at)));
};

// Arrays and objects on a fresh module that frees or keeps: every layout
// (numbers, values, bytes, words) pushed past several growths, each item
// read back against a JavaScript mirror, stores inside and at the length,
// the traps outside, the headers' kinds and power-of-two blocks, reserve,
// join against Array.prototype.join, an object's new and grow, and whether
// a grown-out block is reused (freeing) or not (keeping).
// The string counts (wasm/frees_runtime.ml): a string's holders past its
// first are the high half of its count of bytes' word. Each step counted as
// a heap step.
function countsScenario(ex, poisoned, heapStart, scratch) {
  const s = checker(`counts (${poisoned ? "poisoning" : "listing"})`);
  const places = laidOut();
  const boxedText = (k) => TAG | BigInt(places[k]);
  const count = (at) => word32(at + 4);
  // A string made: its count 0 (one holder), even in a block whose bytes
  // were dirty before (a maker writes its count of bytes' word whole).
  const dirty = ex.allocate(32);
  new Uint8Array(memory.buffer, dirty, 32).fill(0xFF);
  if (!poisoned) ex.free(dirty, 32);
  const a = ex.string_concat(boxedText(6), boxedText(9));
  const at = recordOf(a);
  s.check(count(at) === 0, `concat's count ${count(at)}, 0 expected`);
  if (!poisoned) s.check(at === dirty, `concat took the dirty block back (${at}, ${dirty})`);
  // text_shared answers its string and adds one; text_dropped takes one.
  s.check(BigInt.asUintN(64, ex.text_shared(a)) === BigInt.asUintN(64, a), "text_shared answers its string");
  s.check(count(at) === 1, `a share: count ${count(at)}`);
  ex.text_shared(a);
  s.check(count(at) === 2, `two shares: count ${count(at)}`);
  ex.text_dropped(at);
  ex.text_dropped(at);
  s.check(count(at) === 0 && word32(at) === 3, `two drops: count ${count(at)}, the string kept`);
  // A string below the heap's start (the area's scratch string, as a
  // constant is) is never counted or freed.
  const view = new DataView(memory.buffer);
  view.setBigUint64(scratch, 2n, true);
  view.setBigUint64(scratch + 8, 2n, true);
  new Uint8Array(memory.buffer, scratch + 16, 2).set([97, 98]);
  s.check(scratch < heapStart, "the scratch string is below the heap's start");
  ex.text_shared(TAG | BigInt(scratch));
  s.check(count(scratch) === 0, `a share below the heap's start: count ${count(scratch)}`);
  ex.text_dropped(scratch);
  s.check(count(scratch) === 0 && word32(scratch) === 2, "a drop below the heap's start: left");
  // texts_shared: each item of a string[] shared.
  const b = ex.string_concat(boxedText(1), boxedText(8));
  const array = ex.array_new(0, 3, 2);
  ex.array_value_push(array, a);
  ex.array_value_push(array, b);
  ex.texts_shared(array);
  s.check(count(at) === 1 && count(recordOf(b)) === 1, `texts_shared: counts ${count(at)}, ${count(recordOf(b))}`);
  // append(s, x, s): in place only at a count of 0 (its one holder).
  const c = ex.string_concat(boxedText(6), boxedText(9));
  const cat = recordOf(c);
  const appended = ex.append(c, boxedText(11), c);
  s.check(recordOf(appended) === cat && word32(cat) === 4, `append at count 0 writes in place (${recordOf(appended)}, ${cat})`);
  ex.text_shared(appended);
  const copied = ex.append(appended, boxedText(11), appended);
  s.check(recordOf(copied) !== cat && count(cat) === 0 && word32(cat) === 4, `append at count 1 copies, the old one dropped to 0, kept (${recordOf(copied)}, count ${count(cat)})`);
  s.check(count(recordOf(copied)) === 0, "append's copy is born counted 0");
  // A string below the heap's start, its own site: never written in place.
  const fromScratch = ex.append(TAG | BigInt(scratch), boxedText(9), TAG | BigInt(scratch));
  s.check(recordOf(fromScratch) !== scratch && word32(scratch) === 2, `append never writes below the heap's start in place (${recordOf(fromScratch)})`);
  if (poisoned) {
    // A drop past the last holder, and a share of a freed string, stop.
    const d = ex.string_concat(boxedText(6), boxedText(9));
    ex.text_dropped(recordOf(d));
    s.traps(() => ex.text_dropped(recordOf(d)), "a drop of a freed string");
    s.traps(() => ex.text_shared(d), "a share of a freed string");
  }
  return s;
}

function heapScenario(ex, freeing) {
  const s = checker(`heap (frees ${freeing ? 1 : 0})`);
  const places = laidOut();
  const boxedText = (k) => TAG | BigInt(places[k]);
  const layouts = [
    { name: "numbers", code: 14, shift: 3, grown: 3, push: ex.array_push, item: ex.array_item, store: ex.array_store,
      value: (i) => [i * 1.5 - 7, -0, NaN, Infinity, 5e-324][i % 5] },
    { name: "values", code: 2, shift: 3, grown: 3, push: ex.array_value_push, item: ex.array_value_item, store: ex.array_value_store,
      value: (i) => boxedText(i % TEXTS.length) },
    { name: "bytes", code: 16, shift: 0, grown: 17, push: ex.array_byte_push, item: ex.array_byte_item, store: ex.array_byte_store,
      value: (i) => (i * 7) % 3 === 0 ? 1 : 0 },
    { name: "words", code: 18, shift: 3, grown: 17, push: ex.array_word_push, item: ex.array_word_item, store: ex.array_word_store,
      value: (i) => BigInt.asIntN(64, BigInt(i) * 0x0123456789ABCDEFn - 1n) },
  ];
  const same = (a, b) => typeof a === "bigint" ? BigInt.asIntN(64, a) === BigInt.asIntN(64, b) : Object.is(a, b);
  for (const L of layouts) {
    const array = ex.array_new(0, L.shift, L.code);
    const record = recordOf(array);
    s.check(codeAt(record - 8) === L.code, `${L.name}: new's header code ${codeAt(record - 8)}`);
    s.check(word32(record) === 0 && Number(word(record + 8)) * (1 << L.shift) >= 32, `${L.name}: new's length and room`);
    const mirror = [];
    // The capacity node expects: new's 32 bytes of items, then at each
    // push onto a full record twice its items' bytes and the header, up to
    // a power of two, less the header.
    let capacity = 32 >> L.shift;
    s.check(Number(word(record + 8)) === capacity, `${L.name}: new's capacity`);
    for (let i = 0; i < 70; i++) {
      const x = L.value(i);
      if (mirror.length >= capacity) {
        const asked = (capacity << (L.shift + 1)) + 8;
        capacity = ((1 << (32 - Math.clz32(asked - 1))) - 8) >> L.shift;
      }
      mirror.push(x);
      s.check(L.push(array, x) === mirror.length, `${L.name}: push ${i} answers the length`);
      s.check(Number(word(record + 8)) === capacity, `${L.name}: capacity ${word(record + 8)} after push ${i}, node expects ${capacity}`);
    }
    const items = word32(record + 16);
    s.check(items !== record + 24 && codeAt(items - 8) === L.grown, `${L.name}: grown items' block kind ${codeAt(items - 8)}`);
    s.check(isPowerOfTwo(askedAt(items - 8) + 8), `${L.name}: grown block is a power of two (${askedAt(items - 8) + 8})`);
    s.check(mirror.every((x, j) => same(L.item(array, j), x)), `${L.name}: every item reads back`);
    s.check(same(L.item(array, -0), mirror[0]), `${L.name}: item at -0 is item 0`);
    for (const bad of [-1, mirror.length, 0.5, NaN, Infinity, -Infinity, 2 ** 32]) s.traps(() => L.item(array, bad), `${L.name}: item(${bad})`);
    const y = L.value(3);
    mirror[5] = y;
    s.check(same(L.store(array, 5, y), y) && same(L.item(array, 5), y), `${L.name}: store inside`);
    // Guards past the length, then the store at the length (a push), then
    // every item again and the guards: a store writes its item alone.
    const stride = 1 << L.shift;
    const guardFrom = word32(record + 16) + (mirror.length + 1) * stride;
    const guardTo = word32(record + 16) + Number(word(record + 8)) * stride;
    new Uint8Array(memory.buffer, guardFrom, Math.max(0, guardTo - guardFrom)).fill(GUARD);
    mirror.push(y);
    s.check(same(L.store(array, mirror.length - 1, y), y) && word32(record) === mirror.length, `${L.name}: store at the length pushes`);
    s.check(mirror.every((x, j) => same(L.item(array, j), x)), `${L.name}: every item reads back after the stores`);
    s.check(new Uint8Array(memory.buffer, guardFrom, Math.max(0, guardTo - guardFrom)).every((b) => b === GUARD), `${L.name}: the bytes past the length are untouched`);
    s.traps(() => L.store(array, mirror.length + 1, y), `${L.name}: store past the length`);
  }
  // new with items asked: the record's room the items' bytes, at least 32,
  // its block (header, record and room) the least power of two that holds
  // them, the room all of the block past the record.
  for (const [count, shift] of [[0, 3], [3, 3], [4, 3], [5, 3], [10, 3], [40, 0], [33, 0]]) {
    const record = recordOf(ex.array_new(count, shift, 14));
    const block = 2 ** Math.ceil(Math.log2(32 + Math.max(32, Math.ceil((count << shift) / 8) * 8)));
    s.check(word32(record) === count && Number(word(record + 8)) === (block - 32) >> shift && askedAt(record - 8) === block - 8, `new(${count}, ${shift})'s length, capacity and block`);
  }
  // reserve: room for the length and the count, the items kept, then no growth.
  for (const [shift, code, grown] of [[3, 14, 3], [0, 16, 17]]) {
    const array = ex.array_new(0, shift, code);
    const record = recordOf(array);
    const push = shift === 3 ? ex.array_push : ex.array_byte_push;
    for (let i = 0; i < 3; i++) push(array, shift === 3 ? i + 0.5 : 1);
    ex.array_reserve(array, 100n, shift);
    const items = word32(record + 16);
    s.check(Number(word(record + 8)) >= 103 && codeAt(items - 8) === grown, `reserve(${shift}): room ${word(record + 8)}, kind ${codeAt(items - 8)}`);
    for (let i = 0; i < 100; i++) push(array, shift === 3 ? i : 0);
    s.check(word32(record + 16) === items && word32(record) === 103, `reserve(${shift}): 100 pushes after it don't grow`);
    s.check((shift === 3 ? ex.array_item(array, 2) : ex.array_byte_item(array, 2)) === (shift === 3 ? 2.5 : 1), `reserve(${shift}): items kept`);
  }
  // join, against Array.prototype.join, separators of 0, 1 and several bytes.
  for (const ks of [[], [1], [1, 2, 0, 5], [10, 10], [0, 0, 0]]) {
    for (const sep of [0, 8, 2]) {
      const array = ex.array_new(0, 3, 2);
      for (const k of ks) ex.array_value_push(array, boxedText(k));
      const joined = ex.array_join(array, boxedText(sep));
      const want = ks.map((k) => TEXTS[k]).join(TEXTS[sep]);
      const units = Number(word(recordOf(joined) + 8));
      s.check(stringOf(joined) === want && units === want.length, `join of [${ks}] by s${sep}`);
    }
  }
  // An object: new's record for each count of entries, asked as the
  // lowering asks it (Objects_runtime.asked_for_entries: its block the least
  // power of two holding the header, the record and that many entries), its
  // capacity all the room past the record; then grow twice, its entries
  // copied, each Entries block a power of two too.
  const powerAtLeast = (n) => 2 ** Math.ceil(Math.log2(n));
  for (const count of [0, 1, 2, 3, 6, 7, 14]) {
    const block = powerAtLeast(8 + 24 + count * 16);
    const made = recordOf(ex.object_new(block - 8));
    s.check(codeAt(made - 8) === 4 && askedAt(made - 8) === block - 8, `object_new(${count})'s header (its block ${block} bytes)`);
    s.check(word(made) === 0n && Number(word(made + 8)) === (block - 32) / 16 && Number(word(made + 8)) >= count && word32(made + 16) === made + 24, `object_new(${count})'s record`);
  }
  const object = ex.object_new(powerAtLeast(8 + 24 + 4 * 16) - 8);
  const record = recordOf(object);
  let capacity = Number(word(record + 8));
  const view = new DataView(memory.buffer);
  for (let k = 0; k < capacity * 16; k++) view.setUint8(record + 24 + k, (k * 37 + 11) & 255);
  for (let round = 0; round < 2; round++) {
    const before = new Uint8Array(memory.buffer, word32(record + 16), capacity * 16).slice();
    ex.object_grow(record);
    const entries = word32(record + 16);
    s.check(Number(word(record + 8)) === capacity * 2 && codeAt(entries - 8) === 5 && askedAt(entries - 8) === powerAtLeast(capacity * 32 + 8) - 8, `object_grow ${round}: capacity, kind and block`);
    s.check(new Uint8Array(memory.buffer, entries, capacity * 16).every((b, k) => b === before[k]), `object_grow ${round}: entries copied`);
    capacity *= 2;
  }
  // An ask past 2^31 (a reserve of 2^31 bytes): no power of two fits an
  // i32, so the growth stops with kava's out-of-memory message, where the
  // class's shift once wrapped to a block of 1 byte.
  {
    const bytes = ex.array_new(0, 0, 16);
    out = { 1: [], 2: [] };
    let code = 0;
    try { ex.array_reserve(bytes, 2n ** 31n, 0); } catch (e) { code = e instanceof Exit ? e.code : -1; }
    const stderr = new TextDecoder().decode(new Uint8Array(out[2]));
    s.check(code === 1 && stderr === OUT_OF_MEMORY, `reserve past 2^31 stops out of memory: exit ${code}, wrote ${JSON.stringify(stderr)}`);
  }
  // A grown-out block's reuse: freed, the next allocate of its class takes
  // it; kept, it doesn't.
  const array = ex.array_new(0, 3, 14);
  const rec = recordOf(array);
  for (let i = 0; i < 5; i++) ex.array_push(array, i);
  const first = word32(rec + 16);
  // Its asked bytes, read before the free overwrites the header's low word
  // with the list's link.
  const asked = askedAt(first - 8);
  for (let i = 5; i < 16; i++) ex.array_push(array, i);
  const block = ex.allocate(asked);
  s.check((block === first - 8) === freeing, `a grown-out block ${freeing ? "is" : "isn't"} reused (${block} vs ${first - 8})`);
  return s;
}

// The text allocate stops with past the memory (Memory_layout.out_of_memory_text), held here.
const OUT_OF_MEMORY = "kava: out of memory: the heap can't grow past what wasm32's memory holds\n";

// The text Number stops with (Arguments.roc's number_text), held here.
const NUMBER_STOP = "wasm: `Number` of text other than a sign and up to 15 digits is not compiled yet";

// process.argv against node's own shape (the path twice, then the
// arguments), its second call the same array; Number of text against
// JavaScript's Number, the forms it compiles.
function argumentsScenario(ex) {
  const s = checker("arguments");
  const array = ex.arguments_array();
  const record = recordOf(array);
  const want = [ARGS[0], ARGS[0], ...ARGS.slice(1)];
  s.check(word32(record) === want.length, `argv's length ${word32(record)}`);
  want.forEach((text, k) => {
    const item = ex.array_value_item(array, k);
    s.check(stringOf(item) === text && Number(word(recordOf(item) + 8)) === text.length, `argv[${k}]`);
  });
  s.check(ex.arguments_array() === array, "argv's second call is the same array");
  const places = laidOut();
  for (const text of ["", "  42 ", "-0", "+7", "0", "123456789012345", "\t\n 9\r", "-123456789012345", "007"]) {
    const k = TEXTS.indexOf(text);
    if (k < 0) { s.check(false, `Number's text ${JSON.stringify(text)} isn't among TEXTS`); continue; }
    const got = ex.number_of_text(TAG | BigInt(places[k]));
    s.check(Object.is(got, Number(text)), `Number(${JSON.stringify(text)}): ${got}`);
  }
  // The texts Number stops on, through the trap routine (the deliberate
  // divergence: node reads some, and gives NaN for the rest): 16 digits, a
  // point, a sign alone, letters, and a non-breaking space, which
  // JavaScript trims and the runtime doesn't.
  for (const text of ["1234567890123456", "1.5", "+", "abc", "\u00A07"]) {
    const k = TEXTS.indexOf(text);
    out = { 1: [], 2: [] };
    let code = 0;
    try { ex.number_of_text(TAG | BigInt(places[k])); } catch (e) { if (e instanceof Exit) code = e.code; else code = -1; }
    const stderr = new TextDecoder().decode(new Uint8Array(out[2]));
    s.check(code === 1 && stderr === NUMBER_STOP + "\n", `Number(${JSON.stringify(text)}) stops: exit ${code}, wrote ${JSON.stringify(stderr)}`);
  }
  return s;
}

// A call's answer as the manifest writes it.
function answerText(value) {
  if (typeof value === "string") return value;
  if (typeof value === "bigint") {
    value = BigInt.asUintN(64, value);
    if ((value >> 48n) === 0xFFFAn) {
      const at = Number(value & 0xFFFFFFFFn);
      const view = new DataView(memory.buffer);
      // The count of bytes is the word's low half; its high half the
      // string's holders past its first (wasm/frees_runtime.ml's counts).
      const count = view.getUint32(at, true);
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
  // WASI's arguments: ARGS, each NUL-ended.
  args_sizes_get(countAt, bytesAt) {
    const view = new DataView(memory.buffer);
    view.setUint32(countAt, ARGS.length, true);
    view.setUint32(bytesAt, ARGS.reduce((n, a) => n + new TextEncoder().encode(a).length + 1, 0), true);
    return 0;
  },
  args_get(pointersAt, bufferAt) {
    const view = new DataView(memory.buffer);
    let at = bufferAt;
    ARGS.forEach((a, k) => {
      const bytes = new TextEncoder().encode(a);
      view.setUint32(pointersAt + 4 * k, at, true);
      new Uint8Array(memory.buffer, at, bytes.length).set(bytes);
      view.setUint8(at + bytes.length, 0);
      at += bytes.length + 1;
    });
    return 0;
  },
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
  if (kind === "heap" || kind === "arguments" || kind === "counts") {
    const result = kind === "heap" ? heapScenario(instance.exports, name === "1")
      : kind === "counts" ? countsScenario(instance.exports, name.split(",")[0] === "1", Number(name.split(",")[1]), Number(name.split(",")[2]))
      : argumentsScenario(instance.exports);
    stepped += result.ran;
    steppedRight += result.ran - result.failed;
    if (result.failed === 0) ran++;
    continue;
  }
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
      if (e instanceof Exit) code = e.code;
      else if (exit === "trap" && e instanceof WebAssembly.RuntimeError) code = "trap";
      else { console.log(`FAIL ${name}(${argumentText}): ${e.message}`); continue; }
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
      want = { 1: unescape(stdout), 2: unescape(stderr), code: exit === "trap" ? "trap" : Number(exit) };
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
console.log(`validated ${validated} of ${modules} modules; ran ${ran} of ${cases} cases; swept ${sweptRight} of ${swept} numbers; stepped ${steppedRight} of ${stepped} heap steps`);
process.exit(validated === modules && ran === cases && sweptRight === swept && steppedRight === stepped ? 0 : 1);
