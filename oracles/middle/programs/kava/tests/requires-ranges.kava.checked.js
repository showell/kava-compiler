// A proved `requires` narrows its parameter where js-x86 starts the
// function's walk (Lowering.roc's `parameter_kind`, reading kava's
// KavaContracts' `entry_ranges`): kava proved it at every call, so the
// remainders below are done unsigned or narrow from it alone. Each shape is
// beside a near miss that stays signed, its remark held in the golden
// beside it (x86/remarks.shale).
//
// `0 <= x`: the `% 4` is an `and`. With no `requires` it stays signed.
function quarter(x) {
  { const result = $kava_rem_i64(x , 4, "`%`", "requires-ranges.kava, line 10, column 12"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (requires-ranges.kava, line 9)"); return result; }
}
function quarterUnproved(x) {
  { const result = $kava_rem_i64(x , 4, "`%`", "requires-ranges.kava, line 13, column 12"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (requires-ranges.kava, line 12)"); return result; }
}
// Both bounds on both sides, with `&&`: a 32-bit `div`. With the dividend
// bounded above alone it stays signed.
function narrow(x, y) {
  { const result = $kava_rem_i64(x , y, "`%`", "requires-ranges.kava, line 18, column 12"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (requires-ranges.kava, line 17)"); return result; }
}
function narrowHalf(x, y) {
  { const result = $kava_rem_i64(x , y, "`%`", "requires-ranges.kava, line 21, column 12"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (requires-ranges.kava, line 20)"); return result; }
}
// The near misses: an `||`, whose sides joined give the type's range; two
// parameters compared, which bounds neither past its type; and a parameter
// the body writes, which takes what the write gives from there on.
function either(x) {
  { const result = $kava_rem_i64(x , 4, "`%`", "requires-ranges.kava, line 27, column 12"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (requires-ranges.kava, line 26)"); return result; }
}
function below(x, y) {
  { const result = $kava_rem_i64(x , 4, "`%`", "requires-ranges.kava, line 30, column 12"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (requires-ranges.kava, line 29)"); return result; }
}
function rewritten(x) {
  x = $kava_i64(x - 10, "`-`", "requires-ranges.kava, line 33, column 9");
  { const result = $kava_rem_i64(x , 4, "`%`", "requires-ranges.kava, line 34, column 12"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (requires-ranges.kava, line 32)"); return result; }
}
// A leaf called in a loop is inlined, and an inlined body's parameter is
// not seeded from its `requires`: it takes the argument's range. Here the
// argument is a call's result, which kava's `ensures` proves at least 0
// and the walk knows only as its type's range, so the inlined `% 4` stays
// signed, while the leaf's own code, seeded, is an `and`.
function atLeastZero(a) {
  let b = a; if (!($kava_is_i64(b))) $kava_fail("kava: type b: i64 failed (requires-ranges.kava, line 42)");
  while (b < 0) b = $kava_i64(b + 4, "`+`", "requires-ranges.kava, line 43, column 23");
  { const result = b; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (requires-ranges.kava, line 41)"); return result; }
}
function leaf(x) {
  { const result = $kava_rem_i64(x , 4, "`%`", "requires-ranges.kava, line 47, column 12"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (requires-ranges.kava, line 46)"); return result; }
}
function leaves(n) {
  let total = 0; if (!($kava_is_i64(total))) $kava_fail("kava: type total: i64 failed (requires-ranges.kava, line 50)");
  for (let i = 0; i < n; (i = $kava_i64(i + 1, "`++`", "requires-ranges.kava, line 51, column 32"), i - 1)) total = $kava_i64(total + leaf(atLeastZero($kava_i64(i - 5, "`-`", "requires-ranges.kava, line 51, column 71"))), "`+`", "requires-ranges.kava, line 51, column 50");
  { const result = total; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (requires-ranges.kava, line 49)"); return result; }
}

console.log(quarter(0), quarter(7), quarter(9007199254740991));
console.log(quarterUnproved(-7), quarterUnproved(7));
console.log(narrow(0, 1), narrow(999, 7), narrow(998, 999));
console.log(narrowHalf(-7, 3), narrowHalf(999, 7));
console.log(either(-7), either(7));
console.log(below(-7, 0), below(7, 8));
console.log(rewritten(3), rewritten(14));
console.log(leaves(9), leaf(6));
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
