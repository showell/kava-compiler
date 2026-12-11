// The near misses of the sizes kava traces through a local's value and a
// counter, and of a claim's size: a copy walks its source, a choice either
// branch, half a length is at most the length, a counter stepped in one
// loop counts to that loop's size, a `requires` that bounds a difference
// makes it a size, walked by a loop or a slice from its smaller name to its
// larger, and an array written out is as long as its items' sizes (an element read of
// one that reaches a parameter is refused, and an item of one walked in a
// loop's head is as long as its items), and a binary search's gap runs from
// `lo`'s first value to `hi`'s, a length the claim names, and a binary search's `while` halves its gap.
function copied(xs) /* cost linear(xs.length) */ {
  const zs = [...xs]; if (!((Array.isArray(zs) && zs.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type zs: i64[] failed (traced_open.kava, line 11)");
  let s = 0; if (!($kava_is_i64(s))) $kava_fail("kava: type s: i64 failed (traced_open.kava, line 12)");
  for (const z of zs) s = $kava_i64(s + ( z), "`+=`", "traced_open.kava, line 13, column 25");
  { const result = s; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (traced_open.kava, line 10)"); return result; }
}

function $kava_size_copied(n) {
  return [Array.from({ length: n }, (_, i) => i)];
}

function chosen(xs, ys) /* cost linear(xs.length + ys.length) */ {
  const zs = xs.length > ys.length ? xs : ys;
  let s = 0; if (!($kava_is_i64(s))) $kava_fail("kava: type s: i64 failed (traced_open.kava, line 23)");
  for (const z of zs) s = $kava_i64(s + ( z), "`+=`", "traced_open.kava, line 24, column 25");
  { const result = s; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (traced_open.kava, line 21)"); return result; }
}

function $kava_size_chosen(n) {
  return [Array.from({ length: n / 2 }, (_, i) => i), Array.from({ length: n / 2 }, (_, i) => i)];
}

function halved(xs) /* cost linear(xs.length) */ {
  const half = $kava_div_i64(xs.length, 2, "`divTrunc`", "traced_open.kava, line 33, column 16");
  let s = 0; if (!($kava_is_i64(s))) $kava_fail("kava: type s: i64 failed (traced_open.kava, line 34)");
  for (let i = 0; i < half; (i = $kava_i64(i + 1, "`++`", "traced_open.kava, line 35, column 35"), i - 1)) s = $kava_i64(s + ( $kava_item(xs, (i), "`[]`", "traced_open.kava, line 35, column 46")), "`+=`", "traced_open.kava, line 35, column 41");
  { const result = s; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (traced_open.kava, line 32)"); return result; }
}

function $kava_size_halved(n) {
  return [Array.from({ length: n }, (_, i) => i)];
}

function counted(xs) /* cost linear(xs.length) */ {
  let n = 0; if (!($kava_is_i64(n))) $kava_fail("kava: type n: i64 failed (traced_open.kava, line 44)");
  for (let i = 0; i < xs.length; (i = $kava_i64(i + 1, "`++`", "traced_open.kava, line 45, column 40"), i - 1)) (n = $kava_i64(n + 1, "`++`", "traced_open.kava, line 45, column 45"), n - 1);
  let s = 0; if (!($kava_is_i64(s))) $kava_fail("kava: type s: i64 failed (traced_open.kava, line 46)");
  for (let j = 0; j < n; (j = $kava_i64(j + 1, "`++`", "traced_open.kava, line 47, column 32"), j - 1)) s = $kava_i64(s + ( $kava_item(xs, (j), "`[]`", "traced_open.kava, line 47, column 43")), "`+=`", "traced_open.kava, line 47, column 38");
  { const result = s; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (traced_open.kava, line 43)"); return result; }
}

function $kava_size_counted(n) {
  return [Array.from({ length: n }, (_, i) => i)];
}

function span(from, to) /* cost linear(to - from) */ {
  let t = 0; if (!($kava_is_i32(t))) $kava_fail("kava: type t: i32 failed (traced_open.kava, line 56)");
  for (let i = from; i < to; (i = $kava_i32(i + 1, "`++`", "traced_open.kava, line 57, column 36"), i - 1)) (t = $kava_i32(t + 1, "`++`", "traced_open.kava, line 57, column 41"), t - 1);
  { const result = t; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (traced_open.kava, line 55)"); return result; }
}

function $kava_size_span(n) {
  return [0, n];
}

function sliced(xs, from, to) /* cost linear(to - from) */ {
  const ys = xs.slice(from, to); if (!((Array.isArray(ys) && ys.every(($kava_item_1) => $kava_is_i32($kava_item_1))))) $kava_fail("kava: type ys: i32[] failed (traced_open.kava, line 66)");
  { const result = $kava_to_i32(ys.length, "traced_open.kava, line 67, column 10"); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (traced_open.kava, line 65)"); return result; }
}

function $kava_size_sliced(n) {
  return [Array.from({ length: n }, (_, i) => i), 0, n];
}

function boxed(xs) /* cost linear(xs.length) */ {
  const box = [xs.length]; if (!((Array.isArray(box) && box.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type box: i64[] failed (traced_open.kava, line 75)");
  let s = 0; if (!($kava_is_i64(s))) $kava_fail("kava: type s: i64 failed (traced_open.kava, line 76)");
  for (const b of box) s = $kava_i64(s + ( b), "`+=`", "traced_open.kava, line 77, column 26");
  { const result = s; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (traced_open.kava, line 74)"); return result; }
}

function $kava_size_boxed(n) {
  return [Array.from({ length: n }, (_, i) => i)];
}

function listed(xs) /* cost linear(xs.length) */ {
  let s = 0; if (!($kava_is_i64(s))) $kava_fail("kava: type s: i64 failed (traced_open.kava, line 86)");
  for (const k of [xs.length]) {
    for (let i = 0; i < k; (i = $kava_i64(i + 1, "`++`", "traced_open.kava, line 88, column 34"), i - 1)) s = $kava_i64(s + ( $kava_item(xs, (i), "`[]`", "traced_open.kava, line 88, column 45")), "`+=`", "traced_open.kava, line 88, column 40");
  }
  { const result = s; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (traced_open.kava, line 85)"); return result; }
}

function $kava_size_listed(n) {
  return [Array.from({ length: n }, (_, i) => i)];
}

function searched(xs) /* cost logarithmic(xs.length) */ {
  let lo = 0; if (!($kava_is_i64(lo))) $kava_fail("kava: type lo: i64 failed (traced_open.kava, line 98)");
  let hi = xs.length; if (!($kava_is_i64(hi))) $kava_fail("kava: type hi: i64 failed (traced_open.kava, line 99)");
  while (lo < hi) {
    const mid = $kava_div_i64($kava_i64($kava_i64(lo + hi, "`+`", "traced_open.kava, line 101, column 29") + 1, "`+`", "traced_open.kava, line 101, column 34"), 2, "`divTrunc`", "traced_open.kava, line 101, column 17");
    if (mid > 0) lo = mid; else hi = $kava_i64(mid - 1, "`-`", "traced_open.kava, line 102, column 42");
  }
  { const result = lo; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (traced_open.kava, line 97)"); return result; }
}

function $kava_size_searched(n) {
  return [Array.from({ length: n }, (_, i) => i)];
}

console.log(searched([1, 2]), listed([1, 2]), boxed([1, 2]), copied([1, 2]), chosen([1], [2, 3]), halved([4, 5, 6]), counted([7, 8]), span(1, 4), sliced([1, 2, 3], 1, 2));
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
