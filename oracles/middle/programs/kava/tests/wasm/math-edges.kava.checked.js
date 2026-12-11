// The methods of Math that are wasm instructions, at their edges, held to
// node (wasm/roc/Math.roc): rounding of ±0.5, -0, the infinities, NaN,
// numbers about 2^52 and 2^53 and huge ones; min and max with NaN and
// with -0 and +0 either way round; fround's rounding, ties to even.
const big = 4503599627370496; if (!(typeof big === "number")) $kava_fail("kava: type big: number failed (math-edges.kava, line 5)");
const huge = 1e308; if (!(typeof huge === "number")) $kava_fail("kava: type huge: number failed (math-edges.kava, line 6)");
const tiny = 5e-324; if (!(typeof tiny === "number")) $kava_fail("kava: type tiny: number failed (math-edges.kava, line 7)");
let zero = 0; if (!(typeof zero === "number")) $kava_fail("kava: type zero: number failed (math-edges.kava, line 8)");
let negative_zero = -zero; if (!(typeof negative_zero === "number")) $kava_fail("kava: type negative_zero: number failed (math-edges.kava, line 9)");
// Typed, the builtins `Infinity` and `NaN` have no known type, so a typed
// parameter takes them spelled as divisions.
const infinity = 1 / 0; if (!(typeof infinity === "number")) $kava_fail("kava: type infinity: number failed (math-edges.kava, line 12)");
const nan = 0 / 0; if (!(typeof nan === "number")) $kava_fail("kava: type nan: number failed (math-edges.kava, line 13)");
function rounded(x) {
  console.log(Math.floor(x), Math.ceil(x), Math.trunc(x));
}
rounded(0.5);
rounded(-0.5);
rounded(1.5);
rounded(-1.5);
rounded(negative_zero);
rounded(zero);
rounded(infinity);
rounded(-infinity);
rounded(nan);
rounded(big - 0.5);
rounded(-big + 0.5);
rounded(big + 1);
rounded(big * 2 - 1);
rounded(big * 2 + 2);
rounded(huge);
rounded(-huge);
rounded(tiny);
rounded(-tiny);
rounded(0.9999999999999999);
rounded(-0.9999999999999999);
console.log(Math.min(zero, negative_zero), Math.min(negative_zero, zero));
console.log(Math.max(zero, negative_zero), Math.max(negative_zero, zero));
console.log(Math.min(NaN, 1), Math.min(1, NaN), Math.max(NaN, 1), Math.max(1, NaN));
console.log(Math.min(Math.min(3, NaN), 1), Math.max(Math.max(-Infinity, 2), 7));
console.log(Math.min(-Infinity, huge));
console.log(Math.abs(negative_zero), Math.abs(-Infinity), Math.abs(NaN), Math.abs(-tiny));
console.log(Math.sqrt(negative_zero), Math.sqrt(-1), Math.sqrt(2), Math.sqrt(Infinity));
console.log(Math.fround(0.1), Math.fround(1.5), Math.fround(16777217), Math.fround(16777219));
console.log(Math.fround(3.4028235677973366e38), Math.fround(1e39), Math.fround(-1e39));
console.log(Math.fround(negative_zero), Math.fround(tiny), Math.fround(NaN), Math.fround(1.401298464324817e-45));
console.log(Math.fround(2.1019476964872256e-45), Math.fround(-huge));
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
