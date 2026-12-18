// An i32 or an i64 holds no -0 (kava/LANGUAGE.md, "No -0"): each operation
// whose JavaScript answer is -0 gives 0 in checked mode, as js-x86 and
// js-to-wasm give it, and as Roc's integers are. Strip mode is plain
// JavaScript, so node prints -0 there. The near misses: 0 and -1 written
// where an integer is wanted, and -0 in a `number` or an untyped place,
// which keep their -0.
function times(a, b) {
  { const result = $kava_i64(a * b, "`*`", "integer-zero.kava, line 8, column 12"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-zero.kava, line 7)"); return result; }
}
function rem(a, b) {
  { const result = $kava_rem_i64(a , b, "`%`", "integer-zero.kava, line 11, column 12"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-zero.kava, line 10)"); return result; }
}
function negated(a) {
  { const result = $kava_i64(-a, "`-`", "integer-zero.kava, line 14, column 10"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-zero.kava, line 13)"); return result; }
}
function negated32(a) {
  { const result = $kava_i32(-a, "`-`", "integer-zero.kava, line 17, column 10"); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (integer-zero.kava, line 16)"); return result; }
}
function rem32(a, b) {
  { const result = $kava_rem_i32(a , b, "`%`", "integer-zero.kava, line 20, column 12"); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (integer-zero.kava, line 19)"); return result; }
}
const zero = 0; if (!($kava_is_i64(zero))) $kava_fail("kava: type zero: i64 failed (integer-zero.kava, line 22)");
const one = -1; if (!($kava_is_i64(one))) $kava_fail("kava: type one: i64 failed (integer-zero.kava, line 23)");
console.log(times(0, -1), times(-5, 0), rem(-4, 2), rem(-9007199254740991, -1));
console.log(negated(0), negated32(0), rem32(-2147483648, -1));
console.log($kava_div_i64(one, 2, "`divTrunc`", "integer-zero.kava, line 26, column 15"), $kava_div_i64(zero, -3, "`divTrunc`", "integer-zero.kava, line 26, column 35"), $kava_floor_div_i64(zero, -3, "`divFloor`", "integer-zero.kava, line 26, column 57"), $kava_div_i64(one, -3, "`divTrunc`", "integer-zero.kava, line 26, column 79"), $kava_floor_div_i64(one, 3, "`divFloor`", "integer-zero.kava, line 26, column 100"));
let x = 0; if (!($kava_is_i64(x))) $kava_fail("kava: type x: i64 failed (integer-zero.kava, line 27)");
x = $kava_i64(-x, "`-`", "integer-zero.kava, line 28, column 5");
console.log(x, 1 / (x));
let m = -5; if (!($kava_is_i64(m))) $kava_fail("kava: type m: i64 failed (integer-zero.kava, line 30)");
m = $kava_i64(m * ( 0), "`*=`", "integer-zero.kava, line 31, column 3");
console.log(m);
let r = -6; if (!($kava_is_i64(r))) $kava_fail("kava: type r: i64 failed (integer-zero.kava, line 33)");
r = $kava_rem_i64(r, ( 3), "`%=`", "integer-zero.kava, line 34, column 3");
console.log(r);
const n = -0; if (!(typeof n === "number")) $kava_fail("kava: type n: number failed (integer-zero.kava, line 36)");
console.log($kava_to_i64(n, "integer-zero.kava, line 37, column 15"), $kava_to_i32(n, "integer-zero.kava, line 37, column 27"), $kava_to_i64(-0, "integer-zero.kava, line 37, column 39"));
console.log(Math.min(0, times(0, -1)), Math.max(rem(-4, 2), 0));
const items = [times(0, -7), rem(-8, 4), negated(0)]; if (!((Array.isArray(items) && items.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type items: i64[] failed (integer-zero.kava, line 39)");
console.log(items, $kava_i64($kava_item(items, (0), "`[]`", "integer-zero.kava, line 40, column 39") + $kava_item(items, (1), "`[]`", "integer-zero.kava, line 40, column 50"), "`+`", "integer-zero.kava, line 40, column 43"));
const small = 0; if (!($kava_is_i32(small))) $kava_fail("kava: type small: i32 failed (integer-zero.kava, line 41)");
const near = 0; if (!($kava_is_i64(near))) $kava_fail("kava: type near: i64 failed (integer-zero.kava, line 42)");
console.log(small, near, -1, n, -0);
const u = -0;
console.log(u, 1 / n);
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
