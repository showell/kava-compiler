// Typed division and remainder done narrow in js-x86 where the ranges prove
// it safe (x86/roc/TypedLowering.roc, `fits_div32` and `remainder_mask`):
// a dividend in [0, 2^32 - 1] by a divisor in [1, 2^32 - 1] (kava's zero
// test before it rules 0 out) is a 32-bit `div`, and a dividend at least 0
// by a constant power of two up to 2^31 is an `and`. Each case is on both
// sides of its boundary: a dividend or a divisor that may be 2^32, or
// negative, keeps the 64-bit `idiv` (and -2^31 by -1 can't fault there); a
// dividend that may be negative keeps the magic multiply, its remainder
// with the dividend's sign; 2^32 is past the `and`'s immediate. The last
// line divides by 0 on the narrow way, which still traps. Each division's
// remark, made narrow or missed with its reason, is held in the golden
// beside it (x86/remarks.shale).
function narrowRem(a, b) {
  { const result = $kava_rem_i64(a , b, "`%`", "integer-narrow-divisions.kava, line 14, column 12"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-narrow-divisions.kava, line 13)"); return result; }
}
function narrowQuot(a, b) {
  { const result = $kava_div_i64(a, b, "`divTrunc`", "integer-narrow-divisions.kava, line 17, column 10"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-narrow-divisions.kava, line 16)"); return result; }
}
function narrowFloor(a, b) {
  { const result = $kava_floor_div_i64(a, b, "`divFloor`", "integer-narrow-divisions.kava, line 20, column 10"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-narrow-divisions.kava, line 19)"); return result; }
}
function wideRem(a, b) {
  { const result = $kava_rem_i64(a , b, "`%`", "integer-narrow-divisions.kava, line 23, column 12"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-narrow-divisions.kava, line 22)"); return result; }
}
function wideQuot(a, b) {
  { const result = $kava_div_i64(a, b, "`divTrunc`", "integer-narrow-divisions.kava, line 26, column 10"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-narrow-divisions.kava, line 25)"); return result; }
}
function signedRem(a, b) {
  { const result = $kava_rem_i64(a , b, "`%`", "integer-narrow-divisions.kava, line 29, column 12"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-narrow-divisions.kava, line 28)"); return result; }
}
function signedQuot(a, b) {
  { const result = $kava_div_i64(a, b, "`divTrunc`", "integer-narrow-divisions.kava, line 32, column 10"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-narrow-divisions.kava, line 31)"); return result; }
}
function signedDivisor(a, b) {
  { const result = $kava_rem_i64(a , b, "`%`", "integer-narrow-divisions.kava, line 35, column 12"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-narrow-divisions.kava, line 34)"); return result; }
}
function wideDivisor(a, b) {
  { const result = $kava_div_i64(a, b, "`divTrunc`", "integer-narrow-divisions.kava, line 38, column 10"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-narrow-divisions.kava, line 37)"); return result; }
}
function thirds(n) {
  let total = 0; if (!($kava_is_i64(total))) $kava_fail("kava: type total: i64 failed (integer-narrow-divisions.kava, line 41)");
  for (let i = 0; i < n; (i = $kava_i64(i + 1, "`++`", "integer-narrow-divisions.kava, line 42, column 32"), i - 1)) total = $kava_i64(total + ($kava_rem_i64(i , 3, "`%`", "integer-narrow-divisions.kava, line 42, column 55")), "`+`", "integer-narrow-divisions.kava, line 42, column 50");
  { const result = total; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-narrow-divisions.kava, line 40)"); return result; }
}
function smallQuot(a, b) {
  { const result = $kava_div_i32(a, b, "`divTrunc`", "integer-narrow-divisions.kava, line 46, column 10"); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (integer-narrow-divisions.kava, line 45)"); return result; }
}

// The quotient of two at least 0 is at least 0, so its `% 4` is an `and`.
function quarters(n) {
  let total = 0; if (!($kava_is_i64(total))) $kava_fail("kava: type total: i64 failed (integer-narrow-divisions.kava, line 51)");
  for (let i = 0; i < n; (i = $kava_i64(i + 1, "`++`", "integer-narrow-divisions.kava, line 52, column 32"), i - 1)) total = $kava_i64(total + ($kava_rem_i64($kava_div_i64(i, 3, "`divTrunc`", "integer-narrow-divisions.kava, line 52, column 53") , 4, "`%`", "integer-narrow-divisions.kava, line 52, column 68")), "`+`", "integer-narrow-divisions.kava, line 52, column 50");
  { const result = total; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-narrow-divisions.kava, line 50)"); return result; }
}
function masks(n) {
  let s = "";
  for (let i = 0; i < n; (i = $kava_i64(i + 1, "`++`", "integer-narrow-divisions.kava, line 57, column 32"), i - 1)) {
    s = s + ($kava_rem_i64(i , 4, "`%`", "integer-narrow-divisions.kava, line 58, column 16")) + "," + ($kava_rem_i64(i , 2147483648, "`%`", "integer-narrow-divisions.kava, line 58, column 32")) + "," + ($kava_rem_i64(i , -8, "`%`", "integer-narrow-divisions.kava, line 58, column 57")) + "," + ($kava_rem_i64(i , 4294967296, "`%`", "integer-narrow-divisions.kava, line 58, column 74")) + " ";
  }
  { const result = s; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (integer-narrow-divisions.kava, line 55)"); return result; }
}
function signedMasks(a) {
  { const result = ($kava_rem_i64(a , 4, "`%`", "integer-narrow-divisions.kava, line 63, column 13")) + "," + ($kava_rem_i64(a , -4, "`%`", "integer-narrow-divisions.kava, line 63, column 29")) + "," + ($kava_rem_i64(a , 2147483648, "`%`", "integer-narrow-divisions.kava, line 63, column 46")); if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (integer-narrow-divisions.kava, line 62)"); return result; }
}

console.log(narrowRem(0, 1), narrowRem(7, 2), narrowRem(4294967295, 4294967295), narrowRem(4294967295, 4294967294), narrowRem(4294967294, 4294967295));
console.log(narrowQuot(0, 1), narrowQuot(7, 2), narrowQuot(4294967295, 1), narrowQuot(4294967295, 4294967295), narrowQuot(4294967294, 4294967295));
console.log(narrowFloor(0, 1), narrowFloor(7, 2), narrowFloor(4294967295, 2), narrowFloor(1, 4294967295));
console.log(wideRem(4294967296, 4294967295), wideRem(9007199254740991, 4294967296), wideRem(5, 3));
console.log(wideQuot(4294967296, 4294967295), wideQuot(9007199254740991, 4294967296), wideQuot(5, 3));
console.log(signedRem(-7, 2), signedRem(7, -2), signedRem(-7, -2), signedRem(-2147483648, -1), signedRem(0, -3));
console.log(signedQuot(-7, 2), signedQuot(7, -2), signedQuot(-7, -2), signedQuot(-2147483648, -1), signedQuot(0, -3));
console.log(signedDivisor(7, -2), signedDivisor(7, 3), wideDivisor(7, 4294967296), wideDivisor(4294967295, 3), thirds(7));
console.log(smallQuot(2147483647, 2), smallQuot(-2147483647, 2), smallQuot(0, 5));
console.log(quarters(0), quarters(1), quarters(40));
console.log(masks(3));
console.log(masks(9));
console.log(signedMasks(-5), signedMasks(5), signedMasks(-2147483649), signedMasks(0));
console.log(narrowRem(9, 0));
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
