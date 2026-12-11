// Conditionals of two integer arms after a comparison, which js-to-wasm
// makes an `i64` `select` with no branch (wasm/roc/LowerSelects.roc): arms 1
// and 0 either way round, two other literals, a negated one, two integer
// variables, each on both sides of its boundary, returned, stored, added
// into a variable and divided as a number. Fib's carry is one, in a loop,
// and its product `c * BASE` is made with no range test, the carry's
// variable holding only 0 or 1. Beside them, the near misses that keep the
// branch: an arm that calls, a fraction, a `number` variable, a literal past
// 2^53, a top-level const, a literal -0; and a product whose operand isn't
// proved small.
const BASE = 10000000; if (!($kava_is_i64(BASE))) $kava_fail("kava: type BASE: i64 failed (integer-select.kava, line 11)");

function carry(s) {
  { const result = s >= BASE ? 1 : 0; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-select.kava, line 13)"); return result; }
}
function notCarry(s) {
  { const result = s >= BASE ? 0 : 1; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-select.kava, line 16)"); return result; }
}
function pick(a, b) {
  { const result = a < b ? 7 : -3; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-select.kava, line 19)"); return result; }
}
function above(a, b, x, y) {
  let r = 0; if (!($kava_is_i64(r))) $kava_fail("kava: type r: i64 failed (integer-select.kava, line 23)");
  r = a > b ? x : y;
  { const result = r; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-select.kava, line 22)"); return result; }
}
function same(a, b, x, y) {
  const r = a === b ? x : y; if (!($kava_is_i64(r))) $kava_fail("kava: type r: i64 failed (integer-select.kava, line 28)");
  { const result = r; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-select.kava, line 27)"); return result; }
}
function apart(a, b, x) {
  let r = 1; if (!($kava_is_i64(r))) $kava_fail("kava: type r: i64 failed (integer-select.kava, line 32)");
  r = $kava_i64(r + ( a !== b ? x : 0), "`+=`", "integer-select.kava, line 33, column 5");
  { const result = $kava_i64(r - 1, "`-`", "integer-select.kava, line 34, column 12"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-select.kava, line 31)"); return result; }
}
function small(a, b) {
  const r = a < b ? 2147483647 : -2147483648; if (!($kava_is_i32(r))) $kava_fail("kava: type r: i32 failed (integer-select.kava, line 37)");
  { const result = r; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (integer-select.kava, line 36)"); return result; }
}
function halved(a, b) {
  { const result = (a < b ? 3 : 4) / 2; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (integer-select.kava, line 40)"); return result; }
}
function twice(x) {
  { const result = $kava_i64(x * 2, "`*`", "integer-select.kava, line 44, column 12"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-select.kava, line 43)"); return result; }
}
function called(a, b) {
  { const result = a < b ? twice(a) : 0; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-select.kava, line 46)"); return result; }
}
function fraction(a, b) {
  { const result = a < b ? 0.5 : 1; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (integer-select.kava, line 49)"); return result; }
}
function doubled(a, b, d) {
  { const result = a < b ? d : 0; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (integer-select.kava, line 52)"); return result; }
}
function past(a, b) {
  { const result = a < b ? 9007199254740994 : 0; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (integer-select.kava, line 55)"); return result; }
}
function upTo(a, b) {
  { const result = a <= b ? BASE : -1; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-select.kava, line 58)"); return result; }
}
function negativeZero(a, b) {
  { const result = a < b ? -0 : 1; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (integer-select.kava, line 61)"); return result; }
}
// A step of fib: a += b in base 10^7 limbs.
function addInto(a, b) {
  let c = 0; if (!($kava_is_i64(c))) $kava_fail("kava: type c: i64 failed (integer-select.kava, line 66)");
  let i = 0; if (!($kava_is_i64(i))) $kava_fail("kava: type i: i64 failed (integer-select.kava, line 67)");
  while (i < a.length) {
    const s = $kava_i64($kava_i64($kava_item(a, (i), "`[]`", "integer-select.kava, line 69, column 21") + $kava_item(b, (i), "`[]`", "integer-select.kava, line 69, column 28"), "`+`", "integer-select.kava, line 69, column 25") + c, "`+`", "integer-select.kava, line 69, column 32"); if (!($kava_is_i64(s))) $kava_fail("kava: type s: i64 failed (integer-select.kava, line 69)");
    c = s >= BASE ? 1 : 0;
    $kava_slot(a, (i), "`[]`", "integer-select.kava, line 71, column 6").item = $kava_i64(s - $kava_i64(c * BASE, "`*`", "integer-select.kava, line 71, column 18"), "`-`", "integer-select.kava, line 71, column 14");
    i = $kava_i64(i + 1, "`+`", "integer-select.kava, line 72, column 11");
  }
  if (c > 0) a.push(c);
}
function limbs(a) {
  let out = ""; if (!(typeof out === "string")) $kava_fail("kava: type out: string failed (integer-select.kava, line 77)");
  for (let i = 0; i < a.length; (i = $kava_i64(i + 1, "`++`", "integer-select.kava, line 78, column 39"), i - 1)) out = out + " " + $kava_item(a, (i), "`[]`", "integer-select.kava, line 78, column 62");
  { const result = out; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (integer-select.kava, line 76)"); return result; }
}
function sums() {
  const x = [9999999, 9999999, 5]; if (!((Array.isArray(x) && x.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type x: i64[] failed (integer-select.kava, line 82)");
  addInto(x, [1, 0, 4]);
  const z = [9999999, 9999999]; if (!((Array.isArray(z) && z.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type z: i64[] failed (integer-select.kava, line 84)");
  addInto(z, [9999999, 9999999]);
  console.log(limbs(x), limbs(z));
}
// The carry's variable is written with a parameter too, so its product
// keeps its test.
function scaled(k, n) {
  let c = 0; if (!($kava_is_i64(c))) $kava_fail("kava: type c: i64 failed (integer-select.kava, line 91)");
  let total = 0; if (!($kava_is_i64(total))) $kava_fail("kava: type total: i64 failed (integer-select.kava, line 92)");
  for (let i = 0; i < n; (i = $kava_i64(i + 1, "`++`", "integer-select.kava, line 93, column 32"), i - 1)) {
    c = i >= 2 ? 1 : 0;
    total = $kava_i64(total + $kava_i64(c * BASE, "`*`", "integer-select.kava, line 95, column 23"), "`+`", "integer-select.kava, line 95, column 19");
  }
  c = k;
  { const result = $kava_i64(total + $kava_i64(c * BASE, "`*`", "integer-select.kava, line 98, column 20"), "`+`", "integer-select.kava, line 98, column 16"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-select.kava, line 90)"); return result; }
}

console.log(carry(9999999), carry(10000000), carry(10000001), carry(-5));
console.log(notCarry(9999999), notCarry(10000000), notCarry(10000001));
console.log(pick(1, 2), pick(2, 2), pick(3, 2), pick(-9007199254740991, 9007199254740991));
console.log(above(3, 2, 11, 12), above(2, 2, 11, 12), above(1, 2, 11, 12));
console.log(above(5, 4, -9007199254740991, 9007199254740991), above(4, 5, -9007199254740991, 9007199254740991));
console.log(same(4, 4, 5, 6), same(4, 3, 5, 6), same(-1, -1, 0, 1));
console.log(apart(4, 4, 8), apart(4, 5, 8), apart(5, 4, -8));
console.log(small(1, 2), small(2, 2), small(-2147483648, 2147483647));
console.log(halved(1, 2), halved(2, 1));
console.log(called(1, 2), called(2, 1), fraction(1, 2), fraction(2, 1), doubled(1, 2, 0.5), doubled(2, 1, 0.5));
console.log(past(1, 2), past(2, 1), upTo(1, 2), upTo(3, 2));
console.log(negativeZero(1, 2), negativeZero(2, 1), 1 / negativeZero(1, 2));
sums();
console.log(scaled(3, 4), scaled(900719925, 0));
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
