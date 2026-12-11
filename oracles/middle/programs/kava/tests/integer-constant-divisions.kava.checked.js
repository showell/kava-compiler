// `divTrunc` and `%` of a typed integer by a constant divisor, which
// js-x86 makes a multiply by a magic number, no `idiv`
// (x86/roc/MagicDivision.roc): divisors of both signs (1, 2, 3, 7, 10,
// 100, powers of two and large ones), each over dividends at 0, ±1, either
// side of the divisor's multiples and i64's edge, ±(2^53 - 1). The
// remainders that are -0 in doubles are 0 here, as an integer holds no -0.
function by1(n) { { const result = $kava_div_i64(n, 1, "`divTrunc`", "integer-constant-divisions.kava, line 7, column 39") + "," + $kava_rem_i64(n , 1, "`%`", "integer-constant-divisions.kava, line 7, column 64"); if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (integer-constant-divisions.kava, line 7)"); return result; } }
function byMinus1(n) { { const result = $kava_div_i64(n, -1, "`divTrunc`", "integer-constant-divisions.kava, line 8, column 44") + "," + $kava_rem_i64(n , -1, "`%`", "integer-constant-divisions.kava, line 8, column 70"); if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (integer-constant-divisions.kava, line 8)"); return result; } }
function by2(n) { { const result = $kava_div_i64(n, 2, "`divTrunc`", "integer-constant-divisions.kava, line 9, column 39") + "," + $kava_rem_i64(n , 2, "`%`", "integer-constant-divisions.kava, line 9, column 64"); if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (integer-constant-divisions.kava, line 9)"); return result; } }
function by3(n) { { const result = $kava_div_i64(n, 3, "`divTrunc`", "integer-constant-divisions.kava, line 10, column 39") + "," + $kava_rem_i64(n , 3, "`%`", "integer-constant-divisions.kava, line 10, column 64"); if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (integer-constant-divisions.kava, line 10)"); return result; } }
function by7(n) { { const result = $kava_div_i64(n, 7, "`divTrunc`", "integer-constant-divisions.kava, line 11, column 39") + "," + $kava_rem_i64(n , 7, "`%`", "integer-constant-divisions.kava, line 11, column 64"); if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (integer-constant-divisions.kava, line 11)"); return result; } }
function byMinus7(n) { { const result = $kava_div_i64(n, -7, "`divTrunc`", "integer-constant-divisions.kava, line 12, column 44") + "," + $kava_rem_i64(n , -7, "`%`", "integer-constant-divisions.kava, line 12, column 70"); if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (integer-constant-divisions.kava, line 12)"); return result; } }
function by10(n) { { const result = $kava_div_i64(n, 10, "`divTrunc`", "integer-constant-divisions.kava, line 13, column 40") + "," + $kava_rem_i64(n , 10, "`%`", "integer-constant-divisions.kava, line 13, column 66"); if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (integer-constant-divisions.kava, line 13)"); return result; } }
function by100(n) { { const result = $kava_div_i64(n, 100, "`divTrunc`", "integer-constant-divisions.kava, line 14, column 41") + "," + $kava_rem_i64(n , 100, "`%`", "integer-constant-divisions.kava, line 14, column 68"); if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (integer-constant-divisions.kava, line 14)"); return result; } }
function by1024(n) { { const result = $kava_div_i64(n, 1024, "`divTrunc`", "integer-constant-divisions.kava, line 15, column 42") + "," + $kava_rem_i64(n , 1024, "`%`", "integer-constant-divisions.kava, line 15, column 70"); if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (integer-constant-divisions.kava, line 15)"); return result; } }
function byMinus1024(n) { { const result = $kava_div_i64(n, -1024, "`divTrunc`", "integer-constant-divisions.kava, line 16, column 47") + "," + $kava_rem_i64(n , -1024, "`%`", "integer-constant-divisions.kava, line 16, column 76"); if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (integer-constant-divisions.kava, line 16)"); return result; } }
function byPrime(n) { { const result = $kava_div_i64(n, 2147483647, "`divTrunc`", "integer-constant-divisions.kava, line 17, column 43") + "," + $kava_rem_i64(n , 2147483647, "`%`", "integer-constant-divisions.kava, line 17, column 77"); if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (integer-constant-divisions.kava, line 17)"); return result; } }
function byMost(n) { { const result = $kava_div_i64(n, 9007199254740991, "`divTrunc`", "integer-constant-divisions.kava, line 18, column 42") + "," + $kava_rem_i64(n , 9007199254740991, "`%`", "integer-constant-divisions.kava, line 18, column 82"); if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (integer-constant-divisions.kava, line 18)"); return result; } }

const dividends = [0, 1, -1, 2, -2, 6, -6, 7, -7, 8, -8, 13, -13, 99, 100, 101, -99, -100, -101,
  1023, 1024, 1025, -1023, -1024, -1025, 2147483646, 2147483647, 2147483648, -2147483647, -2147483648,
  9007199254740990, 9007199254740991, -9007199254740990, -9007199254740991]; if (!((Array.isArray(dividends) && dividends.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type dividends: i64[] failed (integer-constant-divisions.kava, line 20)");
for (const n of dividends) {
  console.log(n, by1(n), byMinus1(n), by2(n), by3(n), by7(n), byMinus7(n), by10(n), by100(n),
    by1024(n), byMinus1024(n), byPrime(n), byMost(n));
}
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
