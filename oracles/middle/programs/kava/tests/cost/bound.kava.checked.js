// The near misses of the cost lies kava refuses (kava/tests/refused/cost-*):
// a nested function's or a second declarator's name beside the parameter it
// would hide, loops counting down or bounded the other way round, a value in
// parentheses or through a chained or logical assignment, a builtin's walked
// argument under a literal bound, a step and a start the function's own
// `requires` bounds, and a `requires` beside a nested function of the same
// name. Each walks only what its claim names.
function shadowed(xs) /* cost linear(xs.length) */ {
  function inner() {
    const xs = []; if (!((Array.isArray(xs) && xs.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type xs: i64[] failed (bound.kava, line 10)");
    { const result = xs.length; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (bound.kava, line 9)"); return result; }
  }
  let s = 0; if (!($kava_is_i64(s))) $kava_fail("kava: type s: i64 failed (bound.kava, line 13)");
  for (const x of xs) s = $kava_i64(s + ( x), "`+=`", "bound.kava, line 14, column 25");
  { const result = $kava_i64(s + inner(), "`+`", "bound.kava, line 15, column 12"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (bound.kava, line 8)"); return result; }
}

function $kava_size_shadowed(n) {
  return [Array.from({ length: n }, (_, i) => i)];
}

function declarators(xs) /* cost linear(xs.length) */ {
  let a = 0, zs = xs; if (!($kava_is_i64(a))) $kava_fail("kava: type a: i64 failed (bound.kava, line 23)");
  for (const z of zs) a = $kava_i64(a + ( z), "`+=`", "bound.kava, line 24, column 25");
  { const result = a; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (bound.kava, line 22)"); return result; }
}

function $kava_size_declarators(n) {
  return [Array.from({ length: n }, (_, i) => i)];
}

function countdown(xs) /* cost linear(xs.length) */ {
  let s = 0; if (!($kava_is_i64(s))) $kava_fail("kava: type s: i64 failed (bound.kava, line 33)");
  for (let i = xs.length; i > 0; (i = $kava_i64(i - 1, "`--`", "bound.kava, line 34, column 40"), i + 1)) s = $kava_i64(s + ( i), "`+=`", "bound.kava, line 34, column 46");
  for (let j = 0; xs.length > j; (j = $kava_i64(j + 1, "`++`", "bound.kava, line 35, column 40"), j - 1)) s = $kava_i64(s + ( j), "`+=`", "bound.kava, line 35, column 46");
  { const result = s; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (bound.kava, line 32)"); return result; }
}

function $kava_size_countdown(n) {
  return [Array.from({ length: n }, (_, i) => i)];
}

function chained(xs) /* cost linear(xs.length) */ {
  let zs = []; if (!((Array.isArray(zs) && zs.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type zs: i64[] failed (bound.kava, line 44)");
  let a = []; if (!((Array.isArray(a) && a.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type a: i64[] failed (bound.kava, line 45)");
  a = zs = (xs);
  zs &&= xs;
  let s = 0; if (!($kava_is_i64(s))) $kava_fail("kava: type s: i64 failed (bound.kava, line 48)");
  for (const z of a) s = $kava_i64(s + ( z), "`+=`", "bound.kava, line 49, column 24");
  for (const z of zs) s = $kava_i64(s + ( z), "`+=`", "bound.kava, line 50, column 25");
  { const result = s; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (bound.kava, line 43)"); return result; }
}

function $kava_size_chained(n) {
  return [Array.from({ length: n }, (_, i) => i)];
}

function joined(xs) /* cost linear(xs.length) */ {
  let t = 0; if (!($kava_is_i64(t))) $kava_fail("kava: type t: i64 failed (bound.kava, line 59)");
  for (let k = 0; k < 3; (k = $kava_i64(k + 1, "`++`", "bound.kava, line 60, column 32"), k - 1)) {
    const ks = [k]; if (!((Array.isArray(ks) && ks.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type ks: i64[] failed (bound.kava, line 61)");
    t = $kava_i64(t + ( ks.concat(xs).length), "`+=`", "bound.kava, line 62, column 7");
  }
  { const result = t; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (bound.kava, line 58)"); return result; }
}

function $kava_size_joined(n) {
  return [Array.from({ length: n }, (_, i) => i)];
}

function stepped(n, step) /* cost linear(n) */ {
  let t = 0; if (!($kava_is_i32(t))) $kava_fail("kava: type t: i32 failed (bound.kava, line 72)");
  for (let i = 0; i < n; i = $kava_i32(i + ( step), "`+=`", "bound.kava, line 73, column 33")) (t = $kava_i32(t + 1, "`++`", "bound.kava, line 73, column 43"), t - 1);
  { const result = t; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (bound.kava, line 71)"); return result; }
}

function $kava_size_stepped(n) {
  return [n, 1];
}

function floored(n, from) /* cost linear(n) */ {
  let t = 0; if (!($kava_is_i32(t))) $kava_fail("kava: type t: i32 failed (bound.kava, line 82)");
  for (let i = from; i < n; (i = $kava_i32(i + 1, "`++`", "bound.kava, line 83, column 35"), i - 1)) (t = $kava_i32(t + 1, "`++`", "bound.kava, line 83, column 40"), t - 1);
  { const result = t; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (bound.kava, line 81)"); return result; }
}

function $kava_size_floored(n) {
  return [n, 0];
}

function scan(k) /* cost linear(k) */ {
  let t = 0; if (!($kava_is_i32(t))) $kava_fail("kava: type t: i32 failed (bound.kava, line 92)");
  for (let i = 0; i < k; (i = $kava_i32(i + 1, "`++`", "bound.kava, line 93, column 32"), i - 1)) (t = $kava_i32(t + 1, "`++`", "bound.kava, line 93, column 37"), t - 1);
  { const result = t; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (bound.kava, line 91)"); return result; }
}

function $kava_size_scan(n) {
  return [n];
}

function helper() {
  function rows(k, n) {
    { const result = $kava_i32(k + n, "`+`", "bound.kava, line 103, column 14"); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (bound.kava, line 102)"); return result; }
  }
  { const result = rows(1, 2); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (bound.kava, line 101)"); return result; }
}

function rows(k, n) /* cost linear(n) */ {
  { const result = scan(k); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (bound.kava, line 108)"); return result; }
}

function $kava_size_rows(n) {
  return [n, n];
}

console.log(shadowed([1, 2]), declarators([3, 4]), countdown([5, 6]), chained([7]), joined([8, 9]));
console.log(stepped(6, 2), floored(5, 1), scan(3), helper(), rows(2, 4));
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
