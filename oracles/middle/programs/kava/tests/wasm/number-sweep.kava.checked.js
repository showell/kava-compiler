// A sweep of 4,000 doubles from a fixed generator, each printed, so that
// wasm/roc/NumberText.roc's text of each is held to node's. The generator is
// Park and Miller's minimal standard (16807 * seed mod 2^31 - 1), exact in
// doubles, written out at each draw (the subset has no closures). Each
// double is a ratio of two draws, which gives significands of every length
// up to 17 digits, scaled by a power of ten from 1e-320 to 1e300 made by
// repeated products, so the exponents cover the subnormals, the layout's
// every form and the largest doubles.
//
// Typed, the seed is an i64 (its product passes i32's range, never 2^53),
// and the ratio a number's.
const m = 2147483647; if (!($kava_is_i64(m))) $kava_fail("kava: type m: i64 failed (number-sweep.kava, line 12)");
let seed = 20261128; if (!($kava_is_i64(seed))) $kava_fail("kava: type seed: i64 failed (number-sweep.kava, line 13)");
let count = 0; if (!($kava_is_i32(count))) $kava_fail("kava: type count: i32 failed (number-sweep.kava, line 14)");
while (count < 4000) {
  seed = $kava_rem_i64(($kava_i64(seed * 16807, "`*`", "number-sweep.kava, line 16, column 16")) , m, "`%`", "number-sweep.kava, line 16, column 25");
  const top = seed; if (!($kava_is_i64(top))) $kava_fail("kava: type top: i64 failed (number-sweep.kava, line 17)");
  seed = $kava_rem_i64(($kava_i64(seed * 16807, "`*`", "number-sweep.kava, line 18, column 16")) , m, "`%`", "number-sweep.kava, line 18, column 25");
  let x = (top) / (seed); if (!(typeof x === "number")) $kava_fail("kava: type x: number failed (number-sweep.kava, line 19)");
  seed = $kava_rem_i64(($kava_i64(seed * 16807, "`*`", "number-sweep.kava, line 20, column 16")) , m, "`%`", "number-sweep.kava, line 20, column 25");
  let steps = $kava_i64(($kava_rem_i64(seed , 63, "`%`", "number-sweep.kava, line 21, column 26")) - 32, "`-`", "number-sweep.kava, line 21, column 32"); if (!($kava_is_i64(steps))) $kava_fail("kava: type steps: i64 failed (number-sweep.kava, line 21)");
  while (steps > 0) {
    x = x * 1e10;
    (steps = $kava_i64(steps - 1, "`--`", "number-sweep.kava, line 24, column 10"), steps + 1);
  }
  while (steps < 0) {
    x = x / 1e10;
    (steps = $kava_i64(steps + 1, "`++`", "number-sweep.kava, line 28, column 10"), steps - 1);
  }
  seed = $kava_rem_i64(($kava_i64(seed * 16807, "`*`", "number-sweep.kava, line 30, column 16")) , m, "`%`", "number-sweep.kava, line 30, column 25");
  const sign = $kava_rem_i64(seed , 2, "`%`", "number-sweep.kava, line 31, column 29") === 0 ? 1 : -1; if (!(typeof sign === "number")) $kava_fail("kava: type sign: number failed (number-sweep.kava, line 31)");
  seed = $kava_rem_i64(($kava_i64(seed * 16807, "`*`", "number-sweep.kava, line 32, column 16")) , m, "`%`", "number-sweep.kava, line 32, column 25");
  console.log(sign * x, x * 1e-7 + ($kava_rem_i64(seed , 1000, "`%`", "number-sweep.kava, line 33, column 50")));
  count = $kava_i32(count + ( 2), "`+=`", "number-sweep.kava, line 34, column 9");
}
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
