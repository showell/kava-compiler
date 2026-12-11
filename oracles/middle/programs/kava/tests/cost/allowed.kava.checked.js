// The near misses of the fourth pass's cost lies: inside a loop, the walked
// array is only read (its length, an element, a keeping method, a copy, a
// keeping helper, a nested function that reads it, a Set of a copy of it), fresh arrays and other
// parameters are only read or grown when they are fresh, a priced method is
// called on an array, and a local that names itself adds to nothing outside.
function length_of(vs) {
  { const result = vs.length; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (allowed.kava, line 6)"); return result; }
}

function reads(xs) /* cost quadratic(xs.length) */ {
  const out = []; if (!((Array.isArray(out) && out.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type out: i64[] failed (allowed.kava, line 11)");
  let t = 0; if (!($kava_is_i64(t))) $kava_fail("kava: type t: i64 failed (allowed.kava, line 12)");
  for (let i = 0; i < xs.length; (i = $kava_i64(i + 1, "`++`", "allowed.kava, line 13, column 40"), i - 1)) {
    t = $kava_i64(t + ( $kava_i64($kava_i64($kava_item(xs, (i), "`[]`", "allowed.kava, line 14, column 12") + length_of(xs), "`+`", "allowed.kava, line 14, column 16") + measured(), "`+`", "allowed.kava, line 14, column 32")), "`+=`", "allowed.kava, line 14, column 7");
    if (xs.includes(i)) out.push(i);
    const seen = new Set(xs.slice(0, xs.length)); if (!((seen instanceof Set && Array.from(seen).every(($kava_member_1) => $kava_is_i64($kava_member_1))))) $kava_fail("kava: type seen: Set<i64> failed (allowed.kava, line 16)");
    t = $kava_i64(t + ( seen.size), "`+=`", "allowed.kava, line 17, column 7");
  }
  { const result = $kava_i64(t + out.length, "`+`", "allowed.kava, line 19, column 12"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (allowed.kava, line 10)"); return result; }
  function measured() {
    { const result = xs.length; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (allowed.kava, line 20)"); return result; }
  }
{ const result = undefined; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (allowed.kava, line 10)"); } }

function $kava_size_reads(n) {
  return [Array.from({ length: n }, (_, i) => i)];
}

function pair(a, b) /* cost linear(a.length) */ {
  let s = 0; if (!($kava_is_i64(s))) $kava_fail("kava: type s: i64 failed (allowed.kava, line 30)");
  for (const x of a) s = $kava_i64(s + ( b.length), "`+=`", "allowed.kava, line 31, column 24");
  { const result = s; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (allowed.kava, line 29)"); return result; }
}

function $kava_size_pair(n) {
  return [Array.from({ length: n }, (_, i) => i), [1]];
}

function collected(xs) /* cost linear(xs.length) */ {
  const items = []; if (!((Array.isArray(items) && items.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type items: i64[] failed (allowed.kava, line 40)");
  let n = 0; if (!($kava_is_i64(n))) $kava_fail("kava: type n: i64 failed (allowed.kava, line 41)");
  for (const x of xs) {
    items.push(x);
    n = Math.max(n, 1);
  }
  { const result = $kava_i64(items.length + n, "`+`", "allowed.kava, line 46, column 23"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (allowed.kava, line 39)"); return result; }
}

function $kava_size_collected(n) {
  return [Array.from({ length: n }, (_, i) => i)];
}

console.log(reads([1, 2, 3]), pair([4, 5], [6]), collected([7, 8]));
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
