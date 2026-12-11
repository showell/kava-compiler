// `**` is an integer power (kava/LANGUAGE.md, 2.2): two i32s or two i64s,
// or one of them with an integer literal, by Roc's square and multiply,
// each product checked. Each answer here fits; the trap-power-*.kava
// programs hold the boundaries' other sides.
function powI32(b, e) {
	{ const result = $kava_pow_i32(b , e, "`**`", "integer-power.kava, line 6, column 11"); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (integer-power.kava, line 5)"); return result; }
}
function powI64(b, e) {
	{ const result = $kava_pow_i64(b , e, "`**`", "integer-power.kava, line 9, column 11"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-power.kava, line 8)"); return result; }
}
// Exponents 0 and 1, a large one that fits, and the i32 boundary from
// both sides: 2^30 and 46340^2 under 2^31, and -2^31 itself.
console.log(powI32(2, 10), powI32(5, 0), powI32(7, 1), powI32(0, 0), powI32(-3, 3));
console.log(powI32(2, 30), powI32(46340, 2), powI32(-2, 31), $kava_pow_i32(powI32(2, 2) , 15, "`**`", "integer-power.kava, line 14, column 75"));
// A negative exponent: 1 for a base of 1, 1 or -1 for -1 by parity.
console.log(powI32(1, -5), powI32(-1, -3), powI32(-1, -4), powI64(1, -7), powI64(-1, -1));
// i64: as far as 2^53 - 1 on each side under node, the checked range.
console.log(powI64(2, 52), powI64(3, 33), powI64(-2, 52), powI64(10, 15), powI64(-3, 33));
// A literal on either side takes the other side's type, and two literals
// take a typed place's.
const two = 2; if (!($kava_is_i32(two))) $kava_fail("kava: type two: i32 failed (integer-power.kava, line 21)");
const three = 3; if (!($kava_is_i64(three))) $kava_fail("kava: type three: i64 failed (integer-power.kava, line 22)");
const literal = $kava_pow_i32(2 , 10, "`**`", "integer-power.kava, line 23, column 24"); if (!($kava_is_i32(literal))) $kava_fail("kava: type literal: i32 failed (integer-power.kava, line 23)");
console.log($kava_pow_i32(two , 3, "`**`", "integer-power.kava, line 24, column 17"), $kava_pow_i32(3 , two, "`**`", "integer-power.kava, line 24, column 25"), $kava_pow_i64(three , 2, "`**`", "integer-power.kava, line 24, column 39"), $kava_pow_i64(2 , three, "`**`", "integer-power.kava, line 24, column 47"), literal, $kava_pow_i32(2 , $kava_pow_i32(3 , two, "`**`", "integer-power.kava, line 24, column 73"), "`**`", "integer-power.kava, line 24, column 68"));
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
