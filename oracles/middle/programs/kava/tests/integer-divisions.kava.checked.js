// Division and remainder of typed integers (x86/INTEGERS.md, §3): js-x86
// does `%`, `divTrunc` and `divFloor` of two Integers by a 64-bit `idiv`.
// Every sign pair, the sizes at each type's edge and one past, and the
// answers that are -0 in doubles, which an integer holds as 0. The rows
// are done three ways: through functions whose parameters are Integers of
// their type's range, inline on item reads, and with a literal divisor.
// The traps have programs of their own (trap-remainder.kava,
// trap-quotient-zero.kava, trap-quotient-past.kava, trap-floor-past.kava).
function rem(a, b) {
  { const result = $kava_rem_i64(a , b, "`%`", "integer-divisions.kava, line 10, column 12"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-divisions.kava, line 9)"); return result; }
}
function quotient(a, b) {
  { const result = $kava_div_i64(a, b, "`divTrunc`", "integer-divisions.kava, line 13, column 10"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-divisions.kava, line 12)"); return result; }
}
function floor(a, b) {
  { const result = $kava_floor_div_i64(a, b, "`divFloor`", "integer-divisions.kava, line 16, column 10"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-divisions.kava, line 15)"); return result; }
}
function rem32(a, b) {
  { const result = $kava_rem_i32(a , b, "`%`", "integer-divisions.kava, line 19, column 12"); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (integer-divisions.kava, line 18)"); return result; }
}
function quotient32(a, b) {
  { const result = $kava_div_i32(a, b, "`divTrunc`", "integer-divisions.kava, line 22, column 10"); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (integer-divisions.kava, line 21)"); return result; }
}
function floor32(a, b) {
  { const result = $kava_floor_div_i32(a, b, "`divFloor`", "integer-divisions.kava, line 25, column 10"); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (integer-divisions.kava, line 24)"); return result; }
}
function row(a, b) {
  console.log(a, b, rem(a, b), quotient(a, b), floor(a, b));
}
function row32(a, b) {
  console.log(a, b, rem32(a, b), quotient32(a, b), floor32(a, b));
}

const pairs = [7, 2, -7, 2, 7, -2, -7, -2, 6, 3, -6, 3, 6, -3, -6, -3, 0, 5, 0, -5, 1, 2, -1, 2, 1, -2, -1, -2]; if (!((Array.isArray(pairs) && pairs.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type pairs: i64[] failed (integer-divisions.kava, line 34)");
let k = 0; if (!($kava_is_i64(k))) $kava_fail("kava: type k: i64 failed (integer-divisions.kava, line 35)");
while ($kava_i64(k + 1, "`+`", "integer-divisions.kava, line 36, column 10") < pairs.length) {
  row($kava_item(pairs, (k), "`[]`", "integer-divisions.kava, line 37, column 12"), $kava_item(pairs, ($kava_i64(k + 1, "`+`", "integer-divisions.kava, line 37, column 25")), "`[]`", "integer-divisions.kava, line 37, column 22"));
  row32($kava_to_i32($kava_item(pairs, (k), "`[]`", "integer-divisions.kava, line 38, column 20"), "integer-divisions.kava, line 38, column 9"), $kava_to_i32($kava_item(pairs, ($kava_i64(k + 1, "`+`", "integer-divisions.kava, line 38, column 40")), "`[]`", "integer-divisions.kava, line 38, column 37"), "integer-divisions.kava, line 38, column 26"));
  console.log($kava_rem_i64($kava_item(pairs, (k), "`[]`", "integer-divisions.kava, line 39, column 22") , $kava_item(pairs, ($kava_i64(k + 1, "`+`", "integer-divisions.kava, line 39, column 36")), "`[]`", "integer-divisions.kava, line 39, column 33"), "`%`", "integer-divisions.kava, line 39, column 26"), $kava_div_i64($kava_item(pairs, (k), "`[]`", "integer-divisions.kava, line 39, column 58"), $kava_item(pairs, ($kava_i64(k + 1, "`+`", "integer-divisions.kava, line 39, column 71")), "`[]`", "integer-divisions.kava, line 39, column 68"), "`divTrunc`", "integer-divisions.kava, line 39, column 44"), $kava_floor_div_i64($kava_item(pairs, (k), "`[]`", "integer-divisions.kava, line 39, column 94"), $kava_item(pairs, ($kava_i64(k + 1, "`+`", "integer-divisions.kava, line 39, column 107")), "`[]`", "integer-divisions.kava, line 39, column 104"), "`divFloor`", "integer-divisions.kava, line 39, column 80"));
  k = $kava_i64(k + 2, "`+`", "integer-divisions.kava, line 40, column 9");
}

// i64's edge, ±(2^53 - 1), and its divisors of size 1, 2 and itself.
const top = 9007199254740991; if (!($kava_is_i64(top))) $kava_fail("kava: type top: i64 failed (integer-divisions.kava, line 44)");
row(top, -1);
row($kava_i64(-top, "`-`", "integer-divisions.kava, line 46, column 5"), -1);
row($kava_i64(-top, "`-`", "integer-divisions.kava, line 47, column 5"), 1);
row(top, 2);
row($kava_i64(-top, "`-`", "integer-divisions.kava, line 49, column 5"), 2);
row($kava_i64(-top, "`-`", "integer-divisions.kava, line 50, column 5"), -2);
row(top, top);
row($kava_i64(-top, "`-`", "integer-divisions.kava, line 52, column 5"), top);
row(1, $kava_i64(-top, "`-`", "integer-divisions.kava, line 53, column 8"));
row(-1, top);
row($kava_i64(top - 1, "`-`", "integer-divisions.kava, line 55, column 9"), top);
row($kava_i64($kava_i64(-top, "`-`", "integer-divisions.kava, line 56, column 5") + 1, "`+`", "integer-divisions.kava, line 56, column 10"), $kava_i64(-top, "`-`", "integer-divisions.kava, line 56, column 15"));

// i32's edge: -2^31 by -1 traps for the quotients (trap-quotient-past.kava,
// trap-floor-past.kava); its remainder is 0. One inside it on either side.
const least = -2147483648; if (!($kava_is_i32(least))) $kava_fail("kava: type least: i32 failed (integer-divisions.kava, line 60)");
const most = 2147483647; if (!($kava_is_i32(most))) $kava_fail("kava: type most: i32 failed (integer-divisions.kava, line 61)");
console.log(rem32(least, -1), rem32(least, 1), rem32(least, most), rem32(most, least));
row32($kava_i32(least + 1, "`+`", "integer-divisions.kava, line 63, column 13"), -1);
row32(least, 1);
row32(least, 2);
row32(least, 3);
row32(most, -1);
row32(most, -2);
row32(most, least);
row32(least, most);

// A literal divisor, the dividend of either sign.
let walked = 0; if (!($kava_is_i64(walked))) $kava_fail("kava: type walked: i64 failed (integer-divisions.kava, line 73)");
for (let i = -9; i < 10; (i = $kava_i64(i + 1, "`++`", "integer-divisions.kava, line 74, column 32"), i - 1)) {
  walked = $kava_i64($kava_i64($kava_i64($kava_i64(walked * 3, "`*`", "integer-divisions.kava, line 75, column 19") + $kava_rem_i64(i , 4, "`%`", "integer-divisions.kava, line 75, column 27"), "`+`", "integer-divisions.kava, line 75, column 23") + $kava_i64($kava_div_i64(i, 4, "`divTrunc`", "integer-divisions.kava, line 75, column 33") * 5, "`*`", "integer-divisions.kava, line 75, column 48"), "`+`", "integer-divisions.kava, line 75, column 31") + $kava_i64($kava_floor_div_i64(i, -4, "`divFloor`", "integer-divisions.kava, line 75, column 54") * 7, "`*`", "integer-divisions.kava, line 75, column 70"), "`+`", "integer-divisions.kava, line 75, column 52");
}
console.log(walked);

// `%=` of an integer slot.
let left = -17; if (!($kava_is_i64(left))) $kava_fail("kava: type left: i64 failed (integer-divisions.kava, line 80)");
left = $kava_rem_i64(left, ( 5), "`%=`", "integer-divisions.kava, line 81, column 6");
let right = 17; if (!($kava_is_i64(right))) $kava_fail("kava: type right: i64 failed (integer-divisions.kava, line 82)");
right = $kava_rem_i64(right, ( -5), "`%=`", "integer-divisions.kava, line 83, column 7");
console.log(left, right);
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
