// `if`s whose test is `&&` of reads with no effect and whose statement
// steps a counter, counted with no branch: an item of a `boolean[]` and a
// boolean local after a bound's test, comparisons and a `--`, an item alone,
// an `i32` counter, a test whose function call is inlined to reads, and a
// read past a bound's test (`k + 1 < xs.length`), whose jump stays; a counter
// stepped by 2 keeps its branch. A test false before a read past the end
// doesn't read it.
function bounded(xs, flag, n) {
  let count = 0; if (!($kava_is_i64(count))) $kava_fail("kava: type count: i64 failed (branch-free.kava, line 9)");
  for (let k = 0; k < n; (k = $kava_i64(k + 1, "`++`", "branch-free.kava, line 10, column 32"), k - 1)) {
    if (k < xs.length && $kava_item(xs, (k), "`[]`", "branch-free.kava, line 11, column 28") && flag) (count = $kava_i64(count + 1, "`++`", "branch-free.kava, line 11, column 46"), count - 1);
  }
  { const result = count; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (branch-free.kava, line 8)"); return result; }
}
function between(lo, hi) {
  let left = 100; if (!($kava_is_i64(left))) $kava_fail("kava: type left: i64 failed (branch-free.kava, line 16)");
  for (let k = 0; k < 10; (k = $kava_i64(k + 1, "`++`", "branch-free.kava, line 17, column 33"), k - 1)) {
    if (lo <= k && k < hi && k !== 5) (left = $kava_i64(left - 1, "`--`", "branch-free.kava, line 18, column 43"), left + 1);
  }
  { const result = left; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (branch-free.kava, line 15)"); return result; }
}
function trees(xs) {
  let n = 0; if (!($kava_is_i32(n))) $kava_fail("kava: type n: i32 failed (branch-free.kava, line 23)");
  for (let k = 0; k < xs.length; (k = $kava_i64(k + 1, "`++`", "branch-free.kava, line 24, column 40"), k - 1)) if ($kava_item(xs, (k), "`[]`", "branch-free.kava, line 24, column 50")) (n = $kava_i32(n + 1, "`++`", "branch-free.kava, line 24, column 56"), n - 1);
  { const result = n; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (branch-free.kava, line 22)"); return result; }
}
function odd(k) {
  { const result = $kava_rem_i64(k , 2, "`%`", "branch-free.kava, line 28, column 12") === 1; if (!(typeof result === "boolean")) $kava_fail("kava: type result: boolean failed (branch-free.kava, line 27)"); return result; }
}
function kept(xs) {
  let called = 0; if (!($kava_is_i64(called))) $kava_fail("kava: type called: i64 failed (branch-free.kava, line 31)");
  let next = 0; if (!($kava_is_i64(next))) $kava_fail("kava: type next: i64 failed (branch-free.kava, line 32)");
  let twice = 0; if (!($kava_is_i64(twice))) $kava_fail("kava: type twice: i64 failed (branch-free.kava, line 33)");
  for (let k = 0; k < xs.length; (k = $kava_i64(k + 1, "`++`", "branch-free.kava, line 34, column 40"), k - 1)) {
    if ($kava_item(xs, (k), "`[]`", "branch-free.kava, line 35, column 11") && odd(k)) (called = $kava_i64(called + 1, "`++`", "branch-free.kava, line 35, column 32"), called - 1);
    if ($kava_i64(k + 1, "`+`", "branch-free.kava, line 36, column 11") < xs.length && $kava_item(xs, ($kava_i64(k + 1, "`+`", "branch-free.kava, line 36, column 35")), "`[]`", "branch-free.kava, line 36, column 32")) (next = $kava_i64(next + 1, "`++`", "branch-free.kava, line 36, column 45"), next - 1);
    if ($kava_item(xs, (k), "`[]`", "branch-free.kava, line 37, column 11")) twice = $kava_i64(twice + ( 2), "`+=`", "branch-free.kava, line 37, column 22");
  }
  { const result = $kava_i64($kava_i64($kava_i64(called * 10000, "`*`", "branch-free.kava, line 39, column 17") + $kava_i64(next * 100, "`*`", "branch-free.kava, line 39, column 32"), "`+`", "branch-free.kava, line 39, column 25") + twice, "`+`", "branch-free.kava, line 39, column 38"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (branch-free.kava, line 30)"); return result; }
}
const xs = [true, false, true, true, false, true]; if (!((Array.isArray(xs) && xs.every(($kava_item_1) => typeof $kava_item_1 === "boolean")))) $kava_fail("kava: type xs: boolean[] failed (branch-free.kava, line 41)");
console.log(bounded(xs, true, 9), bounded(xs, false, 9), bounded(xs, true, 0));
console.log(between(2, 8), between(8, 2), between(0, 10));
console.log(trees(xs), trees([]));
console.log(kept(xs));
// An empty array, the last one made, read past its end only while the test
// is false: the branch-free read loads nothing of the array.
function guarded(xs, flag, from, n) {
  let count = 0; if (!($kava_is_i64(count))) $kava_fail("kava: type count: i64 failed (branch-free.kava, line 49)");
  for (let k = from; k < $kava_i64(from + n, "`+`", "branch-free.kava, line 50, column 36"); (k = $kava_i64(k + 1, "`++`", "branch-free.kava, line 50, column 42"), k - 1)) {
    if (flag && $kava_item(xs, (k), "`[]`", "branch-free.kava, line 51, column 19")) (count = $kava_i64(count + 1, "`++`", "branch-free.kava, line 51, column 29"), count - 1);
  }
  { const result = count; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (branch-free.kava, line 48)"); return result; }
}
function positive(ys, flag, n) {
  let count = 0; if (!($kava_is_i64(count))) $kava_fail("kava: type count: i64 failed (branch-free.kava, line 56)");
  for (let k = 0; k < n; (k = $kava_i64(k + 1, "`++`", "branch-free.kava, line 57, column 32"), k - 1)) {
    if (flag && $kava_item(ys, (k), "`[]`", "branch-free.kava, line 58, column 19") > 0) (count = $kava_i64(count + 1, "`++`", "branch-free.kava, line 58, column 33"), count - 1);
  }
  { const result = count; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (branch-free.kava, line 55)"); return result; }
}
const noNumbers = []; if (!((Array.isArray(noNumbers) && noNumbers.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type noNumbers: number[] failed (branch-free.kava, line 62)");
console.log(positive(noNumbers, false, 5));
const last = []; if (!((Array.isArray(last) && last.every(($kava_item_1) => typeof $kava_item_1 === "boolean")))) $kava_fail("kava: type last: boolean[] failed (branch-free.kava, line 64)");
console.log(guarded(last, false, 0, 5), guarded(last, false, 3000000000, 5));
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
