// The edges an integer kind must get right, held to node (wasm/SPLIT.md's
// lane 6; x86/README.md, "An integer kind"): ±2^31, 2^53's edges, -0 from a
// product and a remainder, `%` of negative dividends, division by 0, and
// counters that leave i32's range or pass 2^53. Every number here is an
// f64 today; a lowering that keeps some of them as integers must still
// print node's lines.
//
// Typed, a value that leaves i32's range is an i64, one that passes 2^53 a
// number, and a division a number's. A typed integer holds no -0
// (kava/LANGUAGE.md, "No -0"), so its product's and its remainder's -0 are 0,
// and the port is held to its checked build (integer-edges.checked.out).
let big = 2147483647; if (!($kava_is_i64(big))) $kava_fail("kava: type big: i64 failed (integer-edges.kava, line 12)");
console.log($kava_i64(big + 1, "`+`", "integer-edges.kava, line 13, column 17"), $kava_i64($kava_i64(-big, "`-`", "integer-edges.kava, line 13, column 22") - 1, "`-`", "integer-edges.kava, line 13, column 27"), $kava_i64($kava_i64(-big, "`-`", "integer-edges.kava, line 13, column 32") - 2, "`-`", "integer-edges.kava, line 13, column 37"), $kava_i64(big * 2, "`*`", "integer-edges.kava, line 13, column 46"));
let edge = 9007199254740991; if (!(typeof edge === "number")) $kava_fail("kava: type edge: number failed (integer-edges.kava, line 14)");
console.log(edge + 1, edge + 2, -edge - 1, -edge - 2);
let zero = 0; if (!($kava_is_i64(zero))) $kava_fail("kava: type zero: i64 failed (integer-edges.kava, line 16)");
console.log($kava_i64(zero * -1, "`*`", "integer-edges.kava, line 17, column 18"), $kava_i64(-1 * zero, "`*`", "integer-edges.kava, line 17, column 27"), $kava_i64($kava_i64(zero * -5, "`*`", "integer-edges.kava, line 17, column 40") + 0, "`+`", "integer-edges.kava, line 17, column 45"), $kava_i64(0 - zero, "`-`", "integer-edges.kava, line 17, column 52"));
console.log(-7 % 3, -6 % 3, 7 % -3, -0 % 5, 5 % -5);
console.log(1 / (zero), -1 / (zero), (zero) / (zero), 7 / 2);
let i = 2147483640; if (!($kava_is_i64(i))) $kava_fail("kava: type i: i64 failed (integer-edges.kava, line 20)");
let steps = 0; if (!($kava_is_i32(steps))) $kava_fail("kava: type steps: i32 failed (integer-edges.kava, line 21)");
while (i < 2147483660) {
  (i = $kava_i64(i + 1, "`++`", "integer-edges.kava, line 23, column 4"), i - 1);
  (steps = $kava_i32(steps + 1, "`++`", "integer-edges.kava, line 24, column 8"), steps - 1);
}
console.log(i, steps);
let j = -2147483640; if (!($kava_is_i64(j))) $kava_fail("kava: type j: i64 failed (integer-edges.kava, line 27)");
while (j > -2147483660) {
  j = $kava_i64(j - ( 3), "`-=`", "integer-edges.kava, line 29, column 5");
}
console.log(j);
// Past 2^53 a double's + 1 rounds: k stops at 2^53.
let k = 9007199254740980; if (!(typeof k === "number")) $kava_fail("kava: type k: number failed (integer-edges.kava, line 33)");
let n = 0; if (!($kava_is_i32(n))) $kava_fail("kava: type n: i32 failed (integer-edges.kava, line 34)");
while (n < 15) {
  k = k + 1;
  (n = $kava_i32(n + 1, "`++`", "integer-edges.kava, line 37, column 4"), n - 1);
}
console.log(k, n);
let p = 1; if (!(typeof p === "number")) $kava_fail("kava: type p: number failed (integer-edges.kava, line 40)");
for (let q = 0; q < 40; (q = $kava_i32(q + 1, "`++`", "integer-edges.kava, line 41, column 31"), q - 1)) {
  p = p * 3;
}
console.log(p);
let m = 0; if (!($kava_is_i32(m))) $kava_fail("kava: type m: i32 failed (integer-edges.kava, line 45)");
for (let r = 0; r < 10; (r = $kava_i32(r + 1, "`++`", "integer-edges.kava, line 46, column 31"), r - 1)) {
  m = $kava_rem_i32(($kava_i32($kava_i32(m * 31, "`*`", "integer-edges.kava, line 47, column 10") + r, "`+`", "integer-edges.kava, line 47, column 15")) , 1000003, "`%`", "integer-edges.kava, line 47, column 20");
}
console.log(m);
let down = 0; if (!($kava_is_i32(down))) $kava_fail("kava: type down: i32 failed (integer-edges.kava, line 50)");
for (let s = 0; s < 5; (s = $kava_i32(s + 1, "`++`", "integer-edges.kava, line 51, column 30"), s - 1)) {
  down = $kava_i32(down - s, "`-`", "integer-edges.kava, line 52, column 15");
}
console.log(down, $kava_rem_i32(down , 4, "`%`", "integer-edges.kava, line 54, column 24"), $kava_i32(down * 0, "`*`", "integer-edges.kava, line 54, column 34"));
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
