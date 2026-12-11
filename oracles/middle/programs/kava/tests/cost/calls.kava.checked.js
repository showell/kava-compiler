// Claims the static check proves, through calls and counted loops, each
// measured too. `isVowel` has no claim, and is constant: its `includes`
// walks a string written out in place, so `vowels` may call it once a
// character. `firstThree` loops a counted three times, and so is constant.
// `weighted` calls `sum`, claimed linear, inside a loop over n: quadratic, as
// claimed.
function isVowel(c) {
  { const result = "aeiou".includes(c); if (!(typeof result === "boolean")) $kava_fail("kava: type result: boolean failed (calls.kava, line 7)"); return result; }
}

function vowels(s) /* cost linear(s.length) */ {
  let count = 0; if (!($kava_is_i64(count))) $kava_fail("kava: type count: i64 failed (calls.kava, line 12)");
  for (const c of s) {
    if (isVowel(c)) (count = $kava_i64(count + 1, "`++`", "calls.kava, line 14, column 26"), count - 1);
  }
  { const result = count; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (calls.kava, line 11)"); return result; }
}

function $kava_size_vowels(n) {
  let s = "";
  for (let i = 0; i < n; i++) s += "kava"[i % 4];
  return [s];
}

function firstThree(xs) /* cost constant */ {
  let t = 0; if (!($kava_is_i64(t))) $kava_fail("kava: type t: i64 failed (calls.kava, line 26)");
  for (let i = 0; i < 3; (i = $kava_i64(i + 1, "`++`", "calls.kava, line 27, column 32"), i - 1)) t = $kava_i64(t + ( $kava_item(xs, (i), "`[]`", "calls.kava, line 27, column 43")), "`+=`", "calls.kava, line 27, column 38");
  { const result = t; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (calls.kava, line 25)"); return result; }
}

function $kava_size_firstThree(n) {
  return [Array.from({ length: n }, (_, i) => i)];
}

function sum(xs) /* cost linear(xs.length) */ {
  let s = 0; if (!($kava_is_i64(s))) $kava_fail("kava: type s: i64 failed (calls.kava, line 36)");
  for (const x of xs) s = $kava_i64(s + ( x), "`+=`", "calls.kava, line 37, column 25");
  { const result = s; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (calls.kava, line 35)"); return result; }
}

function $kava_size_sum(n) {
  return [Array.from({ length: n }, (_, i) => i)];
}

function weighted(xs) /* cost quadratic(xs.length) */ {
  let count = 0; if (!($kava_is_i64(count))) $kava_fail("kava: type count: i64 failed (calls.kava, line 46)");
  for (const x of xs) count = $kava_i64(count + ( $kava_i64(x * sum(xs), "`*`", "calls.kava, line 47, column 34")), "`+=`", "calls.kava, line 47, column 29");
  { const result = count; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (calls.kava, line 45)"); return result; }
}

function $kava_size_weighted(n) {
  return [Array.from({ length: n }, (_, i) => i % 7)];
}

console.log(vowels("javascript"), firstThree([4, 5, 6, 7]), sum([1, 2]), weighted([1, 2, 3]));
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
