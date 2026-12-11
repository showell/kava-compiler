// Each form kava refuses for its count (kava/tests/refused/arity-*.kava)
// beside the one it takes: a slice with both ends or a copy by `[...xs]`,
// one push a call or a loop of them, a join with its separator, and a
// search from a position by `indexOfFrom` or a loop, a sort with its
// comparator, `Math.max` and `Math.min` of two (nested for three), one array
// a `concat`, one value an `unshift`, and `fill` of the whole array. kava
// holds a spread literal only in a typed place, so the copy is named.
const xs = [1, 2, 3, 1]; if (!((Array.isArray(xs) && xs.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type xs: i64[] failed (arity-replacements.kava, line 8)");
const s = "abcabc"; if (!(typeof s === "string")) $kava_fail("kava: type s: string failed (arity-replacements.kava, line 9)");
const copy = [...xs]; if (!((Array.isArray(copy) && copy.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type copy: i64[] failed (arity-replacements.kava, line 10)");
console.log(copy.join(","), xs.slice(1, xs.length).join(","), s.slice(2, s.length));
const ys = [5, 6]; if (!((Array.isArray(ys) && ys.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type ys: i64[] failed (arity-replacements.kava, line 12)");
const out = []; if (!((Array.isArray(out) && out.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type out: i64[] failed (arity-replacements.kava, line 13)");
out.push(1);
out.push(2);
for (const y of ys) out.push(y);
console.log(out.join(","), out.join("-"));
console.log((s).indexOf( "b", 2), (s).indexOf( "b", 2) >= 0, s.indexOf("c"), s.includes("ca"));
let found = -1; if (!($kava_is_i64(found))) $kava_fail("kava: type found: i64 failed (arity-replacements.kava, line 19)");
for (let i = 1; i < xs.length && found < 0; (i = $kava_i64(i + 1, "`++`", "arity-replacements.kava, line 20, column 51"), i - 1)) if ($kava_item(xs, (i), "`[]`", "arity-replacements.kava, line 20, column 61") === 1) found = i;
console.log(found, xs.indexOf(3), xs.includes(2));
const sorted = [...xs]; if (!((Array.isArray(sorted) && sorted.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type sorted: i64[] failed (arity-replacements.kava, line 22)");
sorted.sort((a, b) => $kava_i64(a - b, "`-`", "arity-replacements.kava, line 23, column 25"));
const a = 1; if (!($kava_is_i64(a))) $kava_fail("kava: type a: i64 failed (arity-replacements.kava, line 24)");
const b = 3; if (!($kava_is_i64(b))) $kava_fail("kava: type b: i64 failed (arity-replacements.kava, line 25)");
const c = 2; if (!($kava_is_i64(c))) $kava_fail("kava: type c: i64 failed (arity-replacements.kava, line 26)");
console.log(sorted.join(","), Math.max(a, Math.max(b, c)), Math.min(a, Math.min(b, c)));
const zs = [9]; if (!((Array.isArray(zs) && zs.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type zs: i64[] failed (arity-replacements.kava, line 28)");
const joined = xs.concat(ys).concat(zs); if (!((Array.isArray(joined) && joined.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type joined: i64[] failed (arity-replacements.kava, line 29)");
const front = [3]; if (!((Array.isArray(front) && front.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type front: i64[] failed (arity-replacements.kava, line 30)");
front.unshift(2);
front.unshift(1);
const filled = [0, 0]; if (!((Array.isArray(filled) && filled.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type filled: i64[] failed (arity-replacements.kava, line 33)");
filled.fill(7);
console.log(joined.join(","), front.join(","), filled.join(","), parseInt("42", 10));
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
