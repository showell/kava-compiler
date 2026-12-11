// `Math.floor(a / b)` of Integers, which wasm lowers to `i64.div_s` where
// js-x86's facts fuse the `/` and the call (a divisor at least 1), rounded
// down for a dividend below 0; and the pairs the facts leave to doubles, a
// divisor that may be 0 or negative, whose floor is Infinity, NaN or -0 as
// JavaScript's; and `%` of Integers, whose -0 the facts keep a double's,
// held to node. A literal `-9` is a negation, a double, so a negative
// Integer here is a difference (`i - 20`).
//
// Typed, an integer's `/` is refused and kava has no floor division (only
// `divTrunc`, rounded toward 0), so each floor is a number's. A typed
// integer holds no -0 (kava/LANGUAGE.md, "No -0"), so its `%`'s -0 is 0,
// and the port is held to its checked build (integer-floor.checked.out).
function floor_sum(from, to, by) {
  let s = 0; if (!(typeof s === "number")) $kava_fail("kava: type s: number failed (integer-floor.kava, line 14)");
  for (let i = from; i < to; (i = $kava_i32(i + 1, "`++`", "integer-floor.kava, line 15, column 36"), i - 1)) s = s + Math.floor(($kava_i32(i - 50, "`-`", "integer-floor.kava, line 15, column 70")) / (by));
  { const result = s; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (integer-floor.kava, line 13)"); return result; }
}
let down = 0; if (!(typeof down === "number")) $kava_fail("kava: type down: number failed (integer-floor.kava, line 18)");
for (let i = 0; i < 41; (i = $kava_i32(i + 1, "`++`", "integer-floor.kava, line 19, column 31"), i - 1)) down = down + Math.floor(($kava_i32(i - 20, "`-`", "integer-floor.kava, line 19, column 71")) / 3);
console.log(down, floor_sum(0, 50, 4), floor_sum(40, 60, 7), floor_sum(50, 100, 1));
let exact = 0; if (!(typeof exact === "number")) $kava_fail("kava: type exact: number failed (integer-floor.kava, line 21)");
for (let i = 0; i < 25; i = $kava_i32(i + ( 4), "`+=`", "integer-floor.kava, line 22, column 32")) exact = exact + Math.floor(($kava_i32(i - 12, "`-`", "integer-floor.kava, line 22, column 76")) / 4);
console.log(exact);
let odd = 0; if (!(typeof odd === "number")) $kava_fail("kava: type odd: number failed (integer-floor.kava, line 24)");
for (let i = 0; i < 9; (i = $kava_i32(i + 1, "`++`", "integer-floor.kava, line 25, column 30"), i - 1)) odd = odd + Math.floor(($kava_i32(i - 4, "`-`", "integer-floor.kava, line 25, column 68")) / 2) * 10 + Math.floor(($kava_i32(i - 4, "`-`", "integer-floor.kava, line 25, column 107")) / 9);
console.log(odd);
let big = 0; if (!(typeof big === "number")) $kava_fail("kava: type big: number failed (integer-floor.kava, line 27)");
for (let i = 0; i < 3; (i = $kava_i32(i + 1, "`++`", "integer-floor.kava, line 28, column 30"), i - 1)) big = big + Math.floor((9007199254740000 - (i)) / 1000);
console.log(big);
let wide = 0; if (!(typeof wide === "number")) $kava_fail("kava: type wide: number failed (integer-floor.kava, line 30)");
for (let i = 0; i < 3; (i = $kava_i32(i + 1, "`++`", "integer-floor.kava, line 31, column 30"), i - 1)) wide = wide + Math.floor(((i) - 9007199254740000) / 1000);
console.log(wide);
let by = 0; if (!(typeof by === "number")) $kava_fail("kava: type by: number failed (integer-floor.kava, line 33)");
for (let i = 0; i < 7; (i = $kava_i32(i + 1, "`++`", "integer-floor.kava, line 34, column 30"), i - 1)) by = by + Math.floor(17 / ($kava_i32(i + 1, "`+`", "integer-floor.kava, line 34, column 71")));
console.log(by);
for (let d = 0; d < 5; (d = $kava_i32(d + 1, "`++`", "integer-floor.kava, line 36, column 30"), d - 1)) {
  console.log($kava_i32(d - 2, "`-`", "integer-floor.kava, line 37, column 17"), Math.floor(5 / ($kava_i32(d - 2, "`-`", "integer-floor.kava, line 37, column 48"))), Math.floor((0 - 5) / ($kava_i32(d - 2, "`-`", "integer-floor.kava, line 37, column 87"))), Math.floor(0 / ($kava_i32(d - 2, "`-`", "integer-floor.kava, line 37, column 120"))));
}
for (let i = 0; i < 13; i = $kava_i32(i + ( 3), "`+=`", "integer-floor.kava, line 39, column 32")) {
  const n = $kava_i32(i - 6, "`-`", "integer-floor.kava, line 40, column 20"); if (!($kava_is_i32(n))) $kava_fail("kava: type n: i32 failed (integer-floor.kava, line 40)");
  console.log(n, $kava_rem_i32(n , 3, "`%`", "integer-floor.kava, line 41, column 20"), $kava_rem_i32(n , 4, "`%`", "integer-floor.kava, line 41, column 27"), $kava_rem_i32(n , ($kava_i32(0 - 4, "`-`", "integer-floor.kava, line 41, column 39")), "`%`", "integer-floor.kava, line 41, column 34"), Math.floor((n) / 2), Math.floor((n) / 1));
}
let rem = 0; if (!($kava_is_i32(rem))) $kava_fail("kava: type rem: i32 failed (integer-floor.kava, line 43)");
for (let i = 0; i < 30; (i = $kava_i32(i + 1, "`++`", "integer-floor.kava, line 44, column 31"), i - 1)) rem = $kava_i32(rem + ($kava_rem_i32(i , 7, "`%`", "integer-floor.kava, line 44, column 50")), "`+`", "integer-floor.kava, line 44, column 45");
console.log(rem, Math.floor(-7 / 2), Math.floor(7 / -2), Math.floor(-0 / 5));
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
