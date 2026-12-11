// A truncating division and a `%` of the same two integers, which
// js-to-wasm makes with one division (wasm/roc/LowerDivisions.roc): the
// division first and the `%` first, a floored division, every sign, a
// dividend near 2^53, an i32 pair, a pair in a loop, and two that aren't
// paired: a write between and the operands crossed.
function forward(a, b) {
  const q = $kava_div_i64(a, b, "`divTrunc`", "div-rem-pairs.kava, line 7, column 18"); if (!($kava_is_i64(q))) $kava_fail("kava: type q: i64 failed (div-rem-pairs.kava, line 7)");
  const r = $kava_rem_i64(a , b, "`%`", "div-rem-pairs.kava, line 8, column 20"); if (!($kava_is_i64(r))) $kava_fail("kava: type r: i64 failed (div-rem-pairs.kava, line 8)");
  { const result = $kava_i64($kava_i64(q * 1000, "`*`", "div-rem-pairs.kava, line 9, column 12") + r, "`+`", "div-rem-pairs.kava, line 9, column 19"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (div-rem-pairs.kava, line 6)"); return result; }
}
function reverse(a, b) {
  const r = $kava_rem_i64(a , b, "`%`", "div-rem-pairs.kava, line 12, column 20"); if (!($kava_is_i64(r))) $kava_fail("kava: type r: i64 failed (div-rem-pairs.kava, line 12)");
  const q = $kava_div_i64(a, b, "`divTrunc`", "div-rem-pairs.kava, line 13, column 18"); if (!($kava_is_i64(q))) $kava_fail("kava: type q: i64 failed (div-rem-pairs.kava, line 13)");
  { const result = $kava_i64($kava_i64(q * 1000, "`*`", "div-rem-pairs.kava, line 14, column 12") + r, "`+`", "div-rem-pairs.kava, line 14, column 19"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (div-rem-pairs.kava, line 11)"); return result; }
}
function floored(a, b) {
  const q = $kava_floor_div_i64(a, b, "`divFloor`", "div-rem-pairs.kava, line 17, column 18"); if (!($kava_is_i64(q))) $kava_fail("kava: type q: i64 failed (div-rem-pairs.kava, line 17)");
  const r = $kava_rem_i64(a , b, "`%`", "div-rem-pairs.kava, line 18, column 20"); if (!($kava_is_i64(r))) $kava_fail("kava: type r: i64 failed (div-rem-pairs.kava, line 18)");
  { const result = $kava_i64($kava_i64(q * 1000, "`*`", "div-rem-pairs.kava, line 19, column 12") + r, "`+`", "div-rem-pairs.kava, line 19, column 19"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (div-rem-pairs.kava, line 16)"); return result; }
}
function flooredAfter(a, b) {
  const r = $kava_rem_i64(a , b, "`%`", "div-rem-pairs.kava, line 22, column 20"); if (!($kava_is_i64(r))) $kava_fail("kava: type r: i64 failed (div-rem-pairs.kava, line 22)");
  const q = $kava_floor_div_i64(a, b, "`divFloor`", "div-rem-pairs.kava, line 23, column 18"); if (!($kava_is_i64(q))) $kava_fail("kava: type q: i64 failed (div-rem-pairs.kava, line 23)");
  { const result = $kava_i64($kava_i64(q * 1000, "`*`", "div-rem-pairs.kava, line 24, column 12") + r, "`+`", "div-rem-pairs.kava, line 24, column 19"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (div-rem-pairs.kava, line 21)"); return result; }
}
function narrow(a, b) {
  const q = $kava_div_i32(a, b, "`divTrunc`", "div-rem-pairs.kava, line 27, column 18"); if (!($kava_is_i32(q))) $kava_fail("kava: type q: i32 failed (div-rem-pairs.kava, line 27)");
  const r = $kava_rem_i32(a , b, "`%`", "div-rem-pairs.kava, line 28, column 20"); if (!($kava_is_i32(r))) $kava_fail("kava: type r: i32 failed (div-rem-pairs.kava, line 28)");
  { const result = $kava_i32($kava_i32(q * 1000, "`*`", "div-rem-pairs.kava, line 29, column 12") + r, "`+`", "div-rem-pairs.kava, line 29, column 19"); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (div-rem-pairs.kava, line 26)"); return result; }
}
function written(a, b) {
  const q = $kava_div_i64(a, b, "`divTrunc`", "div-rem-pairs.kava, line 32, column 18"); if (!($kava_is_i64(q))) $kava_fail("kava: type q: i64 failed (div-rem-pairs.kava, line 32)");
  a = $kava_i64(a + 1, "`+`", "div-rem-pairs.kava, line 33, column 9");
  const r = $kava_rem_i64(a , b, "`%`", "div-rem-pairs.kava, line 34, column 20"); if (!($kava_is_i64(r))) $kava_fail("kava: type r: i64 failed (div-rem-pairs.kava, line 34)");
  { const result = $kava_i64($kava_i64(q * 1000, "`*`", "div-rem-pairs.kava, line 35, column 12") + r, "`+`", "div-rem-pairs.kava, line 35, column 19"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (div-rem-pairs.kava, line 31)"); return result; }
}
function crossed(a, b) {
  const q = $kava_div_i64(a, b, "`divTrunc`", "div-rem-pairs.kava, line 38, column 18"); if (!($kava_is_i64(q))) $kava_fail("kava: type q: i64 failed (div-rem-pairs.kava, line 38)");
  const r = $kava_rem_i64(b , a, "`%`", "div-rem-pairs.kava, line 39, column 20"); if (!($kava_is_i64(r))) $kava_fail("kava: type r: i64 failed (div-rem-pairs.kava, line 39)");
  { const result = $kava_i64($kava_i64(q * 1000, "`*`", "div-rem-pairs.kava, line 40, column 12") + r, "`+`", "div-rem-pairs.kava, line 40, column 19"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (div-rem-pairs.kava, line 37)"); return result; }
}
function walk(n, w) {
  let sum = 0; if (!($kava_is_i64(sum))) $kava_fail("kava: type sum: i64 failed (div-rem-pairs.kava, line 43)");
  for (let i = $kava_i64(-n, "`-`", "div-rem-pairs.kava, line 44, column 21"); i < n; (i = $kava_i64(i + 1, "`++`", "div-rem-pairs.kava, line 44, column 33"), i - 1)) {
    const row = $kava_div_i64(i, w, "`divTrunc`", "div-rem-pairs.kava, line 45, column 22"); if (!($kava_is_i64(row))) $kava_fail("kava: type row: i64 failed (div-rem-pairs.kava, line 45)");
    const column = $kava_rem_i64(i , w, "`%`", "div-rem-pairs.kava, line 46, column 27"); if (!($kava_is_i64(column))) $kava_fail("kava: type column: i64 failed (div-rem-pairs.kava, line 46)");
    sum = $kava_i64($kava_i64(sum + $kava_i64(row * 1000, "`*`", "div-rem-pairs.kava, line 47, column 21"), "`+`", "div-rem-pairs.kava, line 47, column 15") + column, "`+`", "div-rem-pairs.kava, line 47, column 28");
  }
  { const result = sum; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (div-rem-pairs.kava, line 42)"); return result; }
}
console.log(forward(17, 5), forward(-17, 5), forward(17, -5), forward(-17, -5), forward(3, 5), forward(-3, 5), forward(0, 7), forward(-15, 5));
console.log(forward(9007199254740991, 9007199254740), forward(-9007199254740991, 9007199254740), forward(-9007199254740991, -9007199254740));
console.log(reverse(17, 5), reverse(-17, 5), reverse(17, -5), reverse(-17, -5), reverse(-3, 5), reverse(0, 7), reverse(-9007199254740991, 9007199254740));
console.log(floored(17, 5), floored(-17, 5), floored(17, -5), floored(-17, -5), floored(-3, 5), floored(-15, 5));
console.log(flooredAfter(17, 5), flooredAfter(-17, 5), flooredAfter(17, -5), flooredAfter(-17, -5), flooredAfter(-3, 5));
console.log(narrow(2147483647, 2147483), narrow(-2147483648, 2147483), narrow(-17, 5), narrow(17, -5));
console.log(written(17, 5), written(-17, 5), written(14, 5), crossed(17, 5), crossed(-17, 5), crossed(5, 17));
console.log(walk(30, 7), walk(30, -4), walk(0, 3));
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
