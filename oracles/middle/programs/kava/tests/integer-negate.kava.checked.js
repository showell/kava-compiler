// Unary `-` of an integer stays an integer in js-x86 (x86/roc/Lowering.roc,
// `negated_integer`): a negative literal argument, a negated parameter, a
// top-level const, at i32's and i64's edges. Where the operand may be 0,
// kava's trap makes the answer 0, never -0, as checked mode's is
// (kava/LANGUAGE.md, "No -0"); strip mode is plain JavaScript and prints -0
// there. An untyped -0 stays JavaScript's. The last line traps: -2^31 has no
// positive i32.
function inc(x) {
  { const result = $kava_i64(x + 1, "`+`", "integer-negate.kava, line 9, column 12"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-negate.kava, line 8)"); return result; }
}
function inc32(x) {
  { const result = $kava_i32(x + 1, "`+`", "integer-negate.kava, line 12, column 12"); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (integer-negate.kava, line 11)"); return result; }
}
function pair(a, b) {
  { const result = $kava_i64($kava_i64(a * 10, "`*`", "integer-negate.kava, line 15, column 12") + b, "`+`", "integer-negate.kava, line 15, column 17"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-negate.kava, line 14)"); return result; }
}
function neg(x) {
  { const result = $kava_i64(-x, "`-`", "integer-negate.kava, line 18, column 10"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-negate.kava, line 17)"); return result; }
}
function neg32(x) {
  { const result = $kava_i32(-x, "`-`", "integer-negate.kava, line 21, column 10"); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (integer-negate.kava, line 20)"); return result; }
}
function show(v) {
  console.log(v);
}
function shown(x) {
  show($kava_i64(-x, "`-`", "integer-negate.kava, line 27, column 8"));
}
function inverse(x) {
  { const result = 1 / $kava_i32(-x, "`-`", "integer-negate.kava, line 30, column 14"); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (integer-negate.kava, line 29)"); return result; }
}
function inverse64(x) {
  { const result = 1 / ($kava_i64(-x, "`-`", "integer-negate.kava, line 33, column 23")); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (integer-negate.kava, line 32)"); return result; }
}
function negatives(n) {
  let s = 0; if (!($kava_is_i64(s))) $kava_fail("kava: type s: i64 failed (integer-negate.kava, line 36)");
  for (let i = 0; i < n; (i = $kava_i64(i + 1, "`++`", "integer-negate.kava, line 37, column 32"), i - 1)) s = $kava_i64(s + ( $kava_i64(-i, "`-`", "integer-negate.kava, line 37, column 41")), "`+=`", "integer-negate.kava, line 37, column 38");
  { const result = s; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-negate.kava, line 35)"); return result; }
}
const low = -5; if (!($kava_is_i64(low))) $kava_fail("kava: type low: i64 failed (integer-negate.kava, line 40)");
const high = 7; if (!($kava_is_i64(high))) $kava_fail("kava: type high: i64 failed (integer-negate.kava, line 41)");
const low32 = -2147483647; if (!($kava_is_i32(low32))) $kava_fail("kava: type low32: i32 failed (integer-negate.kava, line 42)");
console.log(inc(-1), inc(1), inc(low), inc(high), inc32(-1), inc($kava_i64(-low, "`-`", "integer-negate.kava, line 43, column 66")));
console.log(pair(-1, -2), pair(2, -3), pair(-4, 5), pair($kava_i64(- -3, "`-`", "integer-negate.kava, line 44, column 58"), $kava_i64(-low, "`-`", "integer-negate.kava, line 44, column 64")));
console.log(inc(-9007199254740990), neg(-9007199254740991), neg(9007199254740991));
console.log(neg(0), neg32(0), neg(-7), neg32(low32), neg32(-2147483647));
const z = neg(0); if (!($kava_is_i64(z))) $kava_fail("kava: type z: i64 failed (integer-negate.kava, line 47)");
let w = 0; if (!($kava_is_i64(w))) $kava_fail("kava: type w: i64 failed (integer-negate.kava, line 48)");
w = $kava_i64(-w, "`-`", "integer-negate.kava, line 49, column 5");
console.log(z, w, inverse(0), inverse64(0), inverse(-2), inverse64(4));
shown(0);
shown(-3);
show(-0);
console.log(negatives(0), negatives(1), negatives(1000));
console.log(neg32(-2147483648));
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
