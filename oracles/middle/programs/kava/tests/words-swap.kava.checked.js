// fib's shape in small (benchmark_kava_programs/fibonacci_bignum.kava): two
// `i64[]`s of base-10 limbs added into each other in place, pushing a limb
// past the end, their names swapped between steps. js-x86 lays both out as
// 64-bit integers (x86/ARRAY_LAYOUTS.md, W1a).
const BASE = 10; if (!($kava_is_i64(BASE))) $kava_fail("kava: type BASE: i64 failed (words-swap.kava, line 5)");
function addInto(a, b) {
  const aLength = a.length; if (!($kava_is_i64(aLength))) $kava_fail("kava: type aLength: i64 failed (words-swap.kava, line 7)");
  const bLength = b.length; if (!($kava_is_i64(bLength))) $kava_fail("kava: type bLength: i64 failed (words-swap.kava, line 8)");
  let carry = 0; if (!($kava_is_i64(carry))) $kava_fail("kava: type carry: i64 failed (words-swap.kava, line 9)");
  let i = 0; if (!($kava_is_i64(i))) $kava_fail("kava: type i: i64 failed (words-swap.kava, line 10)");
  while (i < aLength) {
    const s = $kava_i64($kava_i64($kava_item(a, (i), "`[]`", "words-swap.kava, line 12, column 21") + $kava_item(b, (i), "`[]`", "words-swap.kava, line 12, column 28"), "`+`", "words-swap.kava, line 12, column 25") + carry, "`+`", "words-swap.kava, line 12, column 32"); if (!($kava_is_i64(s))) $kava_fail("kava: type s: i64 failed (words-swap.kava, line 12)");
    carry = s >= BASE ? 1 : 0;
    $kava_slot(a, (i), "`[]`", "words-swap.kava, line 14, column 6").item = $kava_i64(s - $kava_i64(carry * BASE, "`*`", "words-swap.kava, line 14, column 22"), "`-`", "words-swap.kava, line 14, column 14");
    i = $kava_i64(i + 1, "`+`", "words-swap.kava, line 15, column 11");
  }
  while (i < bLength) {
    const s = $kava_i64($kava_item(b, (i), "`[]`", "words-swap.kava, line 18, column 21") + carry, "`+`", "words-swap.kava, line 18, column 25"); if (!($kava_is_i64(s))) $kava_fail("kava: type s: i64 failed (words-swap.kava, line 18)");
    carry = s >= BASE ? 1 : 0;
    a.push($kava_i64(s - $kava_i64(carry * BASE, "`*`", "words-swap.kava, line 20, column 22"), "`-`", "words-swap.kava, line 20, column 14"));
    i = $kava_i64(i + 1, "`+`", "words-swap.kava, line 21, column 11");
  }
  if (carry > 0) a.push(carry);
}
function digits(limbs) {
  let s = ""; if (!(typeof s === "string")) $kava_fail("kava: type s: string failed (words-swap.kava, line 26)");
  let i = $kava_i64(limbs.length - 1, "`-`", "words-swap.kava, line 27, column 29"); if (!($kava_is_i64(i))) $kava_fail("kava: type i: i64 failed (words-swap.kava, line 27)");
  while (i >= 0) {
    s = s + $kava_item(limbs, (i), "`[]`", "words-swap.kava, line 29, column 18");
    i = $kava_i64(i - 1, "`-`", "words-swap.kava, line 30, column 11");
  }
  { const result = s; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (words-swap.kava, line 25)"); return result; }
}
function main() {
  let lo = [0]; if (!((Array.isArray(lo) && lo.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type lo: i64[] failed (words-swap.kava, line 35)");
  let hi = [1]; if (!((Array.isArray(hi) && hi.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type hi: i64[] failed (words-swap.kava, line 36)");
  let j = 0; if (!($kava_is_i64(j))) $kava_fail("kava: type j: i64 failed (words-swap.kava, line 37)");
  while (j < 30) {
    addInto(lo, hi);
    const t = lo; if (!((Array.isArray(t) && t.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type t: i64[] failed (words-swap.kava, line 40)");
    lo = hi;
    hi = t;
    j = $kava_i64(j + 1, "`+`", "words-swap.kava, line 43, column 11");
  }
  console.log("F(30) is " + digits(lo) + ", F(31) is " + digits(hi));
}
main();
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
