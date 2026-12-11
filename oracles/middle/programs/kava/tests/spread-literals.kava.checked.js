// A spread in an array literal builds a new array: `[...xs]` a copy that
// changes without touching the original, `[...a, ...b]`, `[...xs, v]`,
// `[v, ...xs]`, an empty spread, a spread of a spread's result, and a
// copy of nested arrays, grown without growing the original (kava refuses
// an item read of one, which would share the row).
// kava holds a spread literal only in a typed place, so each is named.
const xs = [1, 2, 3]; if (!((Array.isArray(xs) && xs.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type xs: i64[] failed (spread-literals.kava, line 7)");
const copy = [...xs]; if (!((Array.isArray(copy) && copy.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type copy: i64[] failed (spread-literals.kava, line 8)");
copy.push(4);
$kava_slot(copy, (0), "`[]`", "spread-literals.kava, line 10, column 5").item = 9;
console.log(xs.join(","), copy.join(","));
const a = [1, 2]; if (!((Array.isArray(a) && a.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type a: i64[] failed (spread-literals.kava, line 12)");
const b = [3]; if (!((Array.isArray(b) && b.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type b: i64[] failed (spread-literals.kava, line 13)");
const none = []; if (!((Array.isArray(none) && none.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type none: i64[] failed (spread-literals.kava, line 14)");
const both = [...a, ...b]; if (!((Array.isArray(both) && both.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type both: i64[] failed (spread-literals.kava, line 15)");
const after = [...a, 7]; if (!((Array.isArray(after) && after.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type after: i64[] failed (spread-literals.kava, line 16)");
const before = [0, ...a]; if (!((Array.isArray(before) && before.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type before: i64[] failed (spread-literals.kava, line 17)");
console.log(both.join(","), after.join(","), before.join(","));
const empty = [...none]; if (!((Array.isArray(empty) && empty.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type empty: i64[] failed (spread-literals.kava, line 19)");
const padded = [...none, ...a, ...none]; if (!((Array.isArray(padded) && padded.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type padded: i64[] failed (spread-literals.kava, line 20)");
const again = [...both, ...a]; if (!((Array.isArray(again) && again.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type again: i64[] failed (spread-literals.kava, line 21)");
const twice = [...[...a, ...b], 4]; if (!((Array.isArray(twice) && twice.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type twice: i64[] failed (spread-literals.kava, line 22)");
console.log(empty.length, padded.join(","), again.join(","), twice.join(","), both.length);
const rows = [[1, 2], [3]]; if (!((Array.isArray(rows) && rows.every(($kava_item_1) => (Array.isArray($kava_item_1) && $kava_item_1.every(($kava_item_2) => $kava_is_i64($kava_item_2))))))) $kava_fail("kava: type rows: i64[][] failed (spread-literals.kava, line 24)");
const shallow = [...rows]; if (!((Array.isArray(shallow) && shallow.every(($kava_item_1) => (Array.isArray($kava_item_1) && $kava_item_1.every(($kava_item_2) => $kava_is_i64($kava_item_2))))))) $kava_fail("kava: type shallow: i64[][] failed (spread-literals.kava, line 25)");
shallow.push([5]);
console.log(rows.length, shallow.length);
const words = ["b", "a"]; if (!((Array.isArray(words) && words.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type words: string[] failed (spread-literals.kava, line 28)");
const sorted = [...words]; if (!((Array.isArray(sorted) && sorted.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type sorted: string[] failed (spread-literals.kava, line 29)");
sorted.sort((p, q) => (p < q ? -1 : p > q ? 1 : 0));
console.log(words.join(","), sorted.join(","));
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
