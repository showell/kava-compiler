// ToInt32 by `| 0` and a floored division of integers, at their edges:
// fractions either way round, -0, NaN, the infinities, 2^31, 2^32 and past
// them, and quotients of every sign pair, whole and not.
//
// Typed, `x | 0` is kava's `wrapI32(x)`, and `Math.floor(a / b)` of two
// i32s is `divFloor(a, b)`. An item read of an array of arrays is refused,
// so the pairs are two arrays walked side by side by one counter.
const xs = [0, -0, 0.5, -0.5, 1.9, -1.9, 2147483647, 2147483648, -2147483648, -2147483649, 4294967296, 4294967297, 1e10, -1e10, 9007199254740991, NaN, Infinity, -Infinity]; if (!((Array.isArray(xs) && xs.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type xs: number[] failed (integer-wrap.kava, line 8)");
let line = ""; if (!(typeof line === "string")) $kava_fail("kava: type line: string failed (integer-wrap.kava, line 9)");
for (const x of xs) line = line + " " + $kava_wrap_i32(x);
console.log(line);
const tops = [7, -7, 7, -7, 6, -6, 0, -1, 2147483647, -2147483648]; if (!((Array.isArray(tops) && tops.every(($kava_item_1) => $kava_is_i32($kava_item_1))))) $kava_fail("kava: type tops: i32[] failed (integer-wrap.kava, line 12)");
const bottoms = [2, 2, -2, -2, 3, 3, 5, 3, 2, 7]; if (!((Array.isArray(bottoms) && bottoms.every(($kava_item_1) => $kava_is_i32($kava_item_1))))) $kava_fail("kava: type bottoms: i32[] failed (integer-wrap.kava, line 13)");
let quotients = ""; if (!(typeof quotients === "string")) $kava_fail("kava: type quotients: string failed (integer-wrap.kava, line 14)");
let k = 0; if (!($kava_is_i64(k))) $kava_fail("kava: type k: i64 failed (integer-wrap.kava, line 15)");
for (const a of tops) {
  let j = 0; if (!($kava_is_i64(j))) $kava_fail("kava: type j: i64 failed (integer-wrap.kava, line 17)");
  for (const b of bottoms) {
    if (j === k) quotients = quotients + " " + $kava_floor_div_i32(a, b, "`divFloor`", "integer-wrap.kava, line 19, column 48");
    (j = $kava_i64(j + 1, "`++`", "integer-wrap.kava, line 20, column 6"), j - 1);
  }
  (k = $kava_i64(k + 1, "`++`", "integer-wrap.kava, line 22, column 4"), k - 1);
}
console.log(quotients);
let h = 0; if (!($kava_is_i32(h))) $kava_fail("kava: type h: i32 failed (integer-wrap.kava, line 25)");
for (let i = 0; i < 1000; (i = $kava_i32(i + 1, "`++`", "integer-wrap.kava, line 26, column 33"), i - 1)) h = $kava_wrap_i32((h) * 31 + (i));
console.log(h);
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
