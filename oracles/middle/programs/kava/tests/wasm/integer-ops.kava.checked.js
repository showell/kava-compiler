// Integers through the operators wasm lowers as i64 where js-x86's facts
// have them (wasm/roc/LowerOperators.roc, `binary_lowered`): counters, `+ - *`, `%`,
// `Math.floor(a / b)`, the comparisons and `===`, an array's `.length`, a
// function's whole-number parameter, and the edges around them (2^31, 2^53,
// -0 from a product, `%` of negative dividends), held to node.
//
// Typed, a floor is a number's (kava has no floor division), a counter past
// i32's range an i64, and one past 2^53 a number. `z`, whose products
// make -0, is a number: an i32 on wasm has no -0 (whether kava's i32 may
// hold -0 is an open question; js-x86 and node keep it, wasm can't).
function digit(bits, place) {
  { const result = Math.floor((bits) / (place)) % 4; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (integer-ops.kava, line 11)"); return result; }
}
function count_below(limit) {
  let n = 0; if (!($kava_is_i32(n))) $kava_fail("kava: type n: i32 failed (integer-ops.kava, line 15)");
  for (let i = 0; i < limit; (i = $kava_i32(i + 1, "`++`", "integer-ops.kava, line 16, column 36"), i - 1)) {
    if ($kava_rem_i32(i , 3, "`%`", "integer-ops.kava, line 17, column 11") === 0) (n = $kava_i32(n + 1, "`++`", "integer-ops.kava, line 17, column 23"), n - 1);
  }
  { const result = n; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (integer-ops.kava, line 14)"); return result; }
}
const places = [1024, 256, 64, 16, 4, 1]; if (!((Array.isArray(places) && places.every(($kava_item_1) => $kava_is_i32($kava_item_1))))) $kava_fail("kava: type places: i32[] failed (integer-ops.kava, line 21)");
let sum = 0; if (!(typeof sum === "number")) $kava_fail("kava: type sum: number failed (integer-ops.kava, line 22)");
for (let bits = 0; bits < 4096; (bits = $kava_i32(bits + 1, "`++`", "integer-ops.kava, line 23, column 42"), bits - 1)) {
  for (const place of places) sum = sum + digit(bits, place);
}
console.log(sum, places.length, $kava_i64($kava_i64(places.length * 2, "`*`", "integer-ops.kava, line 26, column 47") - 1, "`-`", "integer-ops.kava, line 26, column 51"));
console.log(count_below(100), count_below(0), count_below(3));
let a = 0; if (!($kava_is_i32(a))) $kava_fail("kava: type a: i32 failed (integer-ops.kava, line 28)");
let b = 0; if (!($kava_is_i32(b))) $kava_fail("kava: type b: i32 failed (integer-ops.kava, line 29)");
for (let i = 0; i < 50; (i = $kava_i32(i + 1, "`++`", "integer-ops.kava, line 30, column 31"), i - 1)) {
  a = $kava_i32(a + $kava_i32(i * i, "`*`", "integer-ops.kava, line 31, column 13"), "`+`", "integer-ops.kava, line 31, column 9");
  b = $kava_i32(b - i, "`-`", "integer-ops.kava, line 32, column 9");
  if ($kava_rem_i32(a , 7, "`%`", "integer-ops.kava, line 33, column 9") === 3 || b < -1200) a = $kava_i32(a - 1, "`-`", "integer-ops.kava, line 33, column 39");
}
console.log(a, b, a > b, a <= b, a === b, a !== b);
let wide = 2147483600; if (!($kava_is_i64(wide))) $kava_fail("kava: type wide: i64 failed (integer-ops.kava, line 36)");
for (let i = 0; i < 100; (i = $kava_i32(i + 1, "`++`", "integer-ops.kava, line 37, column 32"), i - 1)) (wide = $kava_i64(wide + 1, "`++`", "integer-ops.kava, line 37, column 40"), wide - 1);
console.log(wide, $kava_i64(wide - 2147483648, "`-`", "integer-ops.kava, line 38, column 24"), $kava_i64(wide * 3, "`*`", "integer-ops.kava, line 38, column 43"));
let near = 9007199254740990; if (!(typeof near === "number")) $kava_fail("kava: type near: number failed (integer-ops.kava, line 39)");
let steps = 0; if (!($kava_is_i32(steps))) $kava_fail("kava: type steps: i32 failed (integer-ops.kava, line 40)");
for (let i = 0; i < 4; (i = $kava_i32(i + 1, "`++`", "integer-ops.kava, line 41, column 30"), i - 1)) {
  near = near + 1;
  steps = $kava_i32(steps + ( 2), "`+=`", "integer-ops.kava, line 43, column 9");
}
console.log(near, steps);
let z = 0; if (!(typeof z === "number")) $kava_fail("kava: type z: number failed (integer-ops.kava, line 46)");
for (let i = 0; i < 3; (i = $kava_i32(i + 1, "`++`", "integer-ops.kava, line 47, column 30"), i - 1)) z = z * -1;
console.log(z, 0 * -1, z * -1);
let r = 0; if (!($kava_is_i32(r))) $kava_fail("kava: type r: i32 failed (integer-ops.kava, line 49)");
for (let i = -9; i < 10; i = $kava_i32(i + ( 3), "`+=`", "integer-ops.kava, line 50, column 33")) r = $kava_i32(r + ($kava_rem_i32(i , 4, "`%`", "integer-ops.kava, line 50, column 50")), "`+`", "integer-ops.kava, line 50, column 45");
console.log(r, -9 % 4, -8 % 4, 9 % -4);
let q = 0; if (!(typeof q === "number")) $kava_fail("kava: type q: number failed (integer-ops.kava, line 52)");
for (let i = -20; i < 21; i = $kava_i32(i + ( 5), "`+=`", "integer-ops.kava, line 53, column 34")) q = q + Math.floor((i) / 3);
console.log(q, Math.floor(-7 / 2), Math.floor(7 / -2), Math.floor(-0 / 5));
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
