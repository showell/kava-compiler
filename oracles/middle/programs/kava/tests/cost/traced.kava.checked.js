// The near misses of the walks kava traces through: parentheses round a
// walked array or an argument, a local assigned the claimed array again, and
// a `requires` bound beside a nested function that binds another name, and a
// counter built in the body and used as a bound, fresh as any local built
// there. Each walks only what its claim names.
function total(vs) /* cost linear(vs.length) */ {
  let s = 0; if (!($kava_is_i64(s))) $kava_fail("kava: type s: i64 failed (traced.kava, line 7)");
  for (const v of vs) s = $kava_i64(s + ( v), "`+=`", "traced.kava, line 8, column 25");
  { const result = s; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (traced.kava, line 6)"); return result; }
}

function $kava_size_total(n) {
  return [Array.from({ length: n }, (_, i) => i)];
}

function wrapped(xs) /* cost linear(xs.length) */ {
  let s = 0; if (!($kava_is_i64(s))) $kava_fail("kava: type s: i64 failed (traced.kava, line 17)");
  for (const x of (xs)) s = $kava_i64(s + ( x), "`+=`", "traced.kava, line 18, column 27");
  { const result = $kava_i64($kava_i64(s + (xs).indexOf(3), "`+`", "traced.kava, line 19, column 12") + total((xs)), "`+`", "traced.kava, line 19, column 30"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (traced.kava, line 16)"); return result; }
}

function $kava_size_wrapped(n) {
  return [Array.from({ length: n }, (_, i) => i)];
}

function reassigned(xs) /* cost linear(xs.length) */ {
  let zs = xs;
  zs = xs.slice(1, xs.length);
  let s = 0; if (!($kava_is_i64(s))) $kava_fail("kava: type s: i64 failed (traced.kava, line 29)");
  for (const z of zs) s = $kava_i64(s + ( z), "`+=`", "traced.kava, line 30, column 25");
  { const result = s; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (traced.kava, line 26)"); return result; }
}

function $kava_size_reassigned(n) {
  return [Array.from({ length: n }, (_, i) => i)];
}

function counted(xs) /* cost linear(xs.length) */ {
  let n = 0; if (!($kava_is_i64(n))) $kava_fail("kava: type n: i64 failed (traced.kava, line 39)");
  for (const x of xs) (n = $kava_i64(n + 1, "`++`", "traced.kava, line 40, column 24"), n - 1);
  let s = 0; if (!($kava_is_i64(s))) $kava_fail("kava: type s: i64 failed (traced.kava, line 41)");
  for (let i = 0; i < n; (i = $kava_i64(i + 1, "`++`", "traced.kava, line 42, column 32"), i - 1)) s = $kava_i64(s + ( $kava_item(xs, (i), "`[]`", "traced.kava, line 42, column 43")), "`+=`", "traced.kava, line 42, column 38");
  { const result = s; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (traced.kava, line 38)"); return result; }
}

function $kava_size_counted(n) {
  return [Array.from({ length: n }, (_, i) => i)];
}

function scan(k) /* cost linear(k) */ {
  let t = 0; if (!($kava_is_i32(t))) $kava_fail("kava: type t: i32 failed (traced.kava, line 51)");
  for (let i = 0; i < k; (i = $kava_i32(i + 1, "`++`", "traced.kava, line 52, column 32"), i - 1)) (t = $kava_i32(t + 1, "`++`", "traced.kava, line 52, column 37"), t - 1);
  { const result = t; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (traced.kava, line 50)"); return result; }
}

function $kava_size_scan(n) {
  return [n];
}

function rows(k, n) /* cost quadratic(n) */ {
  function twice(j) {
    { const result = $kava_i32(j + j, "`+`", "traced.kava, line 62, column 14"); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (traced.kava, line 61)"); return result; }
  }
  let t = 0; if (!($kava_is_i32(t))) $kava_fail("kava: type t: i32 failed (traced.kava, line 64)");
  for (let j = 0; j < n; (j = $kava_i32(j + 1, "`++`", "traced.kava, line 65, column 32"), j - 1)) t = $kava_i32(t + ( scan(k)), "`+=`", "traced.kava, line 65, column 38");
  { const result = twice(t); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (traced.kava, line 60)"); return result; }
}

function $kava_size_rows(n) {
  return [n, n];
}

console.log(wrapped([1, 2, 3]), reassigned([4, 5]), counted([6, 7]), scan(3), rows(2, 4));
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
