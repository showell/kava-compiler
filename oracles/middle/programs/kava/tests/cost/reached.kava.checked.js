// The near misses of the fifth pass's cost lies: functions reached through
// several calls that only read the walked array, another parameter read
// through an alias and a helper, destructuring into a fresh local, a Set
// made of a copy, a holder of no member of the family, and a helper
// given an array written in place (once a rest parameter, which the check
// now refuses: adversarial pass 13).
function f(xs) /* cost linear(xs.length) */ {
  let s = 0; if (!($kava_is_i64(s))) $kava_fail("kava: type s: i64 failed (reached.kava, line 8)");
  for (let i = 0; i < xs.length; (i = $kava_i64(i + 1, "`++`", "reached.kava, line 9, column 40"), i - 1)) s = $kava_i64(s + ( a()), "`+=`", "reached.kava, line 9, column 46");
  { const result = s; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (reached.kava, line 7)"); return result; }
  function a() {
    { const result = b(); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (reached.kava, line 11)"); return result; }
  }
  function b() {
    { const result = c(); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (reached.kava, line 14)"); return result; }
  }
  function c() {
    { const result = $kava_item(xs, (0), "`[]`", "reached.kava, line 18, column 14"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (reached.kava, line 17)"); return result; }
  }
{ const result = undefined; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (reached.kava, line 7)"); } }

function $kava_size_f(n) {
  return [Array.from({ length: n }, (_, i) => i)];
}

function peek(p) {
  { const result = p.length; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (reached.kava, line 26)"); return result; }
}

function g(a, b) /* cost linear(a.length) */ {
  const c = b;
  let s = 0; if (!($kava_is_i64(s))) $kava_fail("kava: type s: i64 failed (reached.kava, line 32)");
  for (let i = 0; i < a.length; (i = $kava_i64(i + 1, "`++`", "reached.kava, line 33, column 39"), i - 1)) s = $kava_i64(s + ( $kava_i64(c.length + peek(b), "`+`", "reached.kava, line 33, column 57")), "`+=`", "reached.kava, line 33, column 45");
  { const result = s; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (reached.kava, line 30)"); return result; }
}

function $kava_size_g(n) {
  return [Array.from({ length: n }, (_, i) => i), [1]];
}

function note(p, rest) {
  { const result = $kava_i64(p + rest.length, "`+`", "reached.kava, line 42, column 12"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (reached.kava, line 41)"); return result; }
}

function h(xs) /* cost linear(xs.length) */ {
  const copy = [...xs]; if (!((Array.isArray(copy) && copy.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type copy: i64[] failed (reached.kava, line 46)");
  const holder = [1]; if (!((Array.isArray(holder) && holder.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type holder: i64[] failed (reached.kava, line 47)");
  let first = 0;
  let s = 0; if (!($kava_is_i64(s))) $kava_fail("kava: type s: i64 failed (reached.kava, line 49)");
  for (let i = 0; i < xs.length; (i = $kava_i64(i + 1, "`++`", "reached.kava, line 50, column 40"), i - 1)) {
    [first] = [$kava_item(xs, (i), "`[]`", "reached.kava, line 51, column 18")];
    s = $kava_i64(s + ( $kava_i64($kava_i64($kava_item(holder, (0), "`[]`", "reached.kava, line 52, column 16") + note(0, [1]), "`+`", "reached.kava, line 52, column 20") + copy.length, "`+`", "reached.kava, line 52, column 35")), "`+=`", "reached.kava, line 52, column 7");
  }
  { const result = s; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (reached.kava, line 45)"); return result; }
}

function $kava_size_h(n) {
  return [Array.from({ length: n }, (_, i) => i)];
}

console.log(f([1, 2]), g([3, 4], [5]), h([6, 7]));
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
