// Arrays of booleans, one byte an item in wasm (wasm/roc/Arrays.roc's
// `item_shift`): pushes past the first room (32) and its doublings, a
// store inside and a store at the length (a push), reads at an index and
// at one past it, `for ... of`, `.length`, an array of them walked and
// pushed to, one in an
// object's field, one passed to a function and returned, and `===` of two.
// Every item is read back next to its neighbours, so a store that wrote 8
// bytes, or a read of 8, shows.
function grown(n) {
  const flags = []; if (!((Array.isArray(flags) && flags.every(($kava_item_1) => typeof $kava_item_1 === "boolean")))) $kava_fail("kava: type flags: boolean[] failed (array-bytes.kava, line 10)");
  for (let i = 0; i < n; (i = $kava_i64(i + 1, "`++`", "array-bytes.kava, line 11, column 32"), i - 1)) flags.push($kava_rem_i64(i , 3, "`%`", "array-bytes.kava, line 11, column 49") === 0);
  { const result = flags; if (!((Array.isArray(result) && result.every(($kava_item_1) => typeof $kava_item_1 === "boolean")))) $kava_fail("kava: type result: boolean[] failed (array-bytes.kava, line 9)"); return result; }
}
function text(flags) {
  let s = ""; if (!(typeof s === "string")) $kava_fail("kava: type s: string failed (array-bytes.kava, line 15)");
  for (const f of flags) s = s + (f ? "1" : "0");
  { const result = s; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (array-bytes.kava, line 14)"); return result; }
}
const a = grown(37); if (!((Array.isArray(a) && a.every(($kava_item_1) => typeof $kava_item_1 === "boolean")))) $kava_fail("kava: type a: boolean[] failed (array-bytes.kava, line 19)");
console.log(a.length, text(a));
$kava_slot(a, (5), "`[]`", "array-bytes.kava, line 21, column 2").item = true;
$kava_slot(a, (6), "`[]`", "array-bytes.kava, line 22, column 2").item = false;
$kava_slot(a, (36), "`[]`", "array-bytes.kava, line 23, column 2").item = false;
$kava_slot(a, (a.length), "`[]`", "array-bytes.kava, line 24, column 2").item = true;
console.log(a.length, text(a));
let ones = 0; if (!($kava_is_i64(ones))) $kava_fail("kava: type ones: i64 failed (array-bytes.kava, line 26)");
for (let i = 0; i < a.length; (i = $kava_i64(i + 1, "`++`", "array-bytes.kava, line 27, column 37"), i - 1)) {
  if ($kava_item(a, (i), "`[]`", "array-bytes.kava, line 28, column 8")) (ones = $kava_i64(ones + 1, "`++`", "array-bytes.kava, line 28, column 17"), ones - 1);
}
let twos = 0; if (!($kava_is_i64(twos))) $kava_fail("kava: type twos: i64 failed (array-bytes.kava, line 30)");
for (let i = 0; $kava_i64(i + 1, "`+`", "array-bytes.kava, line 31, column 24") < a.length; (i = $kava_i64(i + 1, "`++`", "array-bytes.kava, line 31, column 41"), i - 1)) {
  if ($kava_item(a, (i), "`[]`", "array-bytes.kava, line 32, column 8") && !$kava_item(a, ($kava_i64(i + 1, "`+`", "array-bytes.kava, line 32, column 20")), "`[]`", "array-bytes.kava, line 32, column 17")) (twos = $kava_i64(twos + 1, "`++`", "array-bytes.kava, line 32, column 30"), twos - 1);
}
console.log(ones, twos);
const rows = [grown(5), [true, true], [false]]; if (!((Array.isArray(rows) && rows.every(($kava_item_1) => (Array.isArray($kava_item_1) && $kava_item_1.every(($kava_item_2) => typeof $kava_item_2 === "boolean")))))) $kava_fail("kava: type rows: boolean[][] failed (array-bytes.kava, line 35)");
for (const row of rows) row.push(true);
let joined = ""; if (!(typeof joined === "string")) $kava_fail("kava: type joined: string failed (array-bytes.kava, line 37)");
for (const row of rows) joined = joined + text(row) + " ";
console.log(joined, rows.length);
const holder = { name: "flags", flags: [false, true, false] }; if (!(($kava_is_record(holder, ["name", "flags"]) && typeof holder.name === "string" && (Array.isArray(holder.flags) && holder.flags.every(($kava_item_1) => typeof $kava_item_1 === "boolean"))))) $kava_fail("kava: type holder: { name: string, flags: boolean[] } failed (array-bytes.kava, line 40)");
holder.flags.push(true);
$kava_slot(holder.flags, (0), "`[]`", "array-bytes.kava, line 42, column 13").item = true;
console.log(holder.name, text(holder.flags), holder.flags.length);
// Loops whose one push a pass is reserved before them (wasm/roc/LowerLoops.roc,
// `presized_loops`): onto an array already holding items, from a counter
// that starts past 0, of no passes, of numbers and of strings; and a loop
// that breaks, which isn't presized and grows as before.
const more = [true]; if (!((Array.isArray(more) && more.every(($kava_item_1) => typeof $kava_item_1 === "boolean")))) $kava_fail("kava: type more: boolean[] failed (array-bytes.kava, line 48)");
for (let i = 3; i < $kava_i64(3 + 9, "`+`", "array-bytes.kava, line 49, column 28"); (i = $kava_i64(i + 1, "`++`", "array-bytes.kava, line 49, column 34"), i - 1)) more.push($kava_rem_i64(i , 2, "`%`", "array-bytes.kava, line 49, column 50") === 0);
for (let i = 5; i < 2; (i = $kava_i64(i + 1, "`++`", "array-bytes.kava, line 50, column 30"), i - 1)) more.push(true);
const halves = [0.5]; if (!((Array.isArray(halves) && halves.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type halves: number[] failed (array-bytes.kava, line 51)");
for (let i = 0; i < more.length; (i = $kava_i64(i + 1, "`++`", "array-bytes.kava, line 52, column 40"), i - 1)) halves.push((i) / 2);
const words = []; if (!((Array.isArray(words) && words.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type words: string[] failed (array-bytes.kava, line 53)");
for (let i = 0; i < 6; (i = $kava_i64(i + 1, "`++`", "array-bytes.kava, line 54, column 30"), i - 1)) words.push("w" + i);
const cut = []; if (!((Array.isArray(cut) && cut.every(($kava_item_1) => typeof $kava_item_1 === "boolean")))) $kava_fail("kava: type cut: boolean[] failed (array-bytes.kava, line 55)");
for (let i = 0; i < 100; (i = $kava_i64(i + 1, "`++`", "array-bytes.kava, line 56, column 32"), i - 1)) {
  if (i === 70) break;
  cut.push(true);
}
let sum = 0; if (!(typeof sum === "number")) $kava_fail("kava: type sum: number failed (array-bytes.kava, line 60)");
for (const h of halves) sum = sum + h;
let said = ""; if (!(typeof said === "string")) $kava_fail("kava: type said: string failed (array-bytes.kava, line 62)");
for (const w of words) said = said + w;
console.log(text(more), more.length, halves.length, sum, said, cut.length);
// Two arrays pushed in turn, in loops that break so neither is presized:
// each grows out of its record's 32 items at its 33rd and from one block to
// the next at its 65th, the old block freed while the other grows.
function turns(n) {
  const left = []; if (!((Array.isArray(left) && left.every(($kava_item_1) => typeof $kava_item_1 === "boolean")))) $kava_fail("kava: type left: boolean[] failed (array-bytes.kava, line 69)");
  const right = []; if (!((Array.isArray(right) && right.every(($kava_item_1) => typeof $kava_item_1 === "boolean")))) $kava_fail("kava: type right: boolean[] failed (array-bytes.kava, line 70)");
  for (let i = 0; i < 1000; (i = $kava_i64(i + 1, "`++`", "array-bytes.kava, line 71, column 35"), i - 1)) {
    if (i === n) break;
    left.push($kava_rem_i64(i , 2, "`%`", "array-bytes.kava, line 73, column 17") === 0);
    right.push($kava_rem_i64(i , 5, "`%`", "array-bytes.kava, line 74, column 18") === 0);
  }
  { const result = text(left) + " " + text(right); if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (array-bytes.kava, line 68)"); return result; }
}
console.log(turns(32));
console.log(turns(33));
console.log(turns(65));
const same = a; if (!((Array.isArray(same) && same.every(($kava_item_1) => typeof $kava_item_1 === "boolean")))) $kava_fail("kava: type same: boolean[] failed (array-bytes.kava, line 81)");
console.log(same === a, grown(3) === grown(3), text(grown(0)).length);
function $kava_fail(message) {
  throw new Error(message);
}
function $kava_is_i32(v) {
  return Number.isInteger(v) && v >= -2147483648 && v <= 2147483647
    && !Object.is(v, -0);
}
function $kava_is_i64(v) {
  return Number.isSafeInteger(v) && !Object.is(v, -0);
}
function $kava_is_record(v, keys) {
  return typeof v === "object" && v !== null && !Array.isArray(v)
    && Object.keys(v).length === keys.length
    && keys.every((k) => Object.prototype.hasOwnProperty.call(v, k));
}
function $kava_poison(message) {
  const fail = () => $kava_fail(message);
  return new Proxy({}, {
    get: fail, set: fail, has: fail, deleteProperty: fail, ownKeys: fail,
    getOwnPropertyDescriptor: fail, defineProperty: fail, getPrototypeOf: fail,
  });
}
function $kava_live(v) {
  if (v !== null && v !== undefined) { v["$kava live"]; }
  return v;
}
function $kava_lend(v, message) {
  if (v === null || (typeof v !== "object" && typeof v !== "function")) {
    return v;
  }
  const fail = () => $kava_fail(message);
  const collection = v instanceof Map || v instanceof Set;
  const writes = ["set", "add", "delete", "clear", $kava_take()];
  // A counted build calls a method by its site's key, a Symbol.
  const names = globalThis.$kava_key_names;
  const name_of = (key) => (names && names.has(key) ? names.get(key) : key);
  return new Proxy(v, {
    get(target, key) {
      const x = Reflect.get(target, key, target);
      if (collection && typeof x === "function") {
        if (writes.includes(name_of(key))) { return fail; }
        return (...args) => $kava_lend(x.apply(target, args), message);
      }
      return typeof x === "function" ? x : $kava_lend(x, message);
    },
    set: fail, defineProperty: fail, deleteProperty: fail, setPrototypeOf: fail,
  });
}
function $kava_take() {
  if ($kava_take.key === undefined) {
    const key = Symbol("kava take");
    const put = (proto, value) => Object.defineProperty(proto, key, { value });
    put(Map.prototype, function (k) {
      const v = this.get(k);
      this.delete(k);
      return v;
    });
    put(Array.prototype, function (i) { return this.splice(i, 1)[0]; });
    put(Object.prototype, function () {
      throw new Error("kava: `take` moves an item out of a Map or an Array");
    });
    $kava_take.key = key;
  }
  return $kava_take.key;
}
function $kava_trap(said, place) {
  process.stderr.write("kava: " + said + " (" + place + ")\n");
  process.exit(1);
}
function $kava_i32(v, what, place) {
  if (v >= -2147483648 && v <= 2147483647) return v + 0;
  $kava_trap("i32 overflow: " + what, place);
}
function $kava_i64(v, what, place) {
  if (v >= -9007199254740991 && v <= 9007199254740991) return v + 0;
  $kava_trap("i64 overflow: " + what, place);
}
function $kava_rem_i32(a, b, what, place) {
  if (b === 0) $kava_trap("i32 remainder by zero: " + what, place);
  return a % b + 0;
}
function $kava_rem_i64(a, b, what, place) {
  if (b === 0) $kava_trap("i64 remainder by zero: " + what, place);
  return a % b + 0;
}
function $kava_div_i32(a, b, what, place) {
  if (b === 0) $kava_trap("i32 division by zero: " + what, place);
  return $kava_i32(Math.trunc(a / b), what, place);
}
function $kava_floor_div_i32(a, b, what, place) {
  if (b === 0) $kava_trap("i32 division by zero: " + what, place);
  return $kava_i32(Math.floor(a / b), what, place);
}
function $kava_floor_div_i64(a, b, what, place) {
  if (b === 0) $kava_trap("i64 division by zero: " + what, place);
  return $kava_i64(Math.floor(a / b), what, place);
}
function $kava_pow(base, exponent, fits, named, what, place) {
  if (exponent < 0) {
    if (base === 1) return 1;
    if (base === -1) return exponent % 2 === 0 ? 1 : -1;
    $kava_trap(named + " power with a negative exponent: " + what, place);
  }
  let result = 1;
  while (exponent > 0) {
    if (exponent % 2 !== 0) result = fits(result * base, what, place);
    exponent = Math.trunc(exponent / 2);
    if (exponent > 0) base = fits(base * base, what, place);
  }
  return result + 0;
}
function $kava_pow_i32(a, b, what, place) {
  return $kava_pow(a, b, $kava_i32, "i32", what, place);
}
function $kava_pow_i64(a, b, what, place) {
  return $kava_pow(a, b, $kava_i64, "i64", what, place);
}
function $kava_wrap_i32(v) {
  return v | 0;
}
function $kava_div_i64(a, b, what, place) {
  if (b === 0) $kava_trap("i64 division by zero: " + what, place);
  return $kava_i64(Math.trunc(a / b), what, place);
}
function $kava_to_i32(v, place) {
  if (Number.isInteger(v) && v >= -2147483648 && v <= 2147483647) return v + 0;
  $kava_trap("toI32 of " + v + " traps: no i32 holds it", place);
}
function $kava_item(xs, i, what, place) {
  const inside = Number.isInteger(i) && i >= 0 && i < xs.length;
  if (inside) return xs[i];
  $kava_trap("item read outside the array: " + what, place);
}
function $kava_slot(xs, i, what, place) {
  return { set item(v) {
    if (Number.isInteger(i) && i >= 0 && i <= xs.length) { xs[i] = v; return; }
    $kava_trap("item stored outside the array: " + what, place);
  } };
}
function $kava_held(v, what, place) {
  if (v !== undefined) return v;
  $kava_trap(what.slice(1, -1) + " of a key the Map doesn't hold: " + what, place);
}
function $kava_to_i64(v, place) {
  if (Number.isSafeInteger(v)) return v + 0;
  $kava_trap("toI64 of " + v + " traps: no i64 holds it", place);
}
