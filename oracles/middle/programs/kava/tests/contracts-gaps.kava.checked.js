// Contracts that read what a value's form says (LANGUAGE.md, "Contracts"):
// a difference bounded by its pair, a typed variable's range whatever it is
// given, a top-level constant, a mask and an integer division.
const STEP = 16; if (!($kava_is_i64(STEP))) $kava_fail("kava: type STEP: i64 failed (contracts-gaps.kava, line 4)");
const TWICE = $kava_i64(STEP * 2, "`*`", "contracts-gaps.kava, line 5, column 25"); if (!($kava_is_i64(TWICE))) $kava_fail("kava: type TWICE: i64 failed (contracts-gaps.kava, line 5)");

// `requires a <= b` bounds `b - a` from below.
function gap(a, b) {
  { const result = $kava_i32(b - a, "`-`", "contracts-gaps.kava, line 9, column 12"); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (contracts-gaps.kava, line 8)"); return result; }
}

// An array's item has no bound, but `x0`'s type does, and the `if` narrows it.
function first_clipped(xs) {
  if (xs.length === 0) { const result = 0; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (contracts-gaps.kava, line 13)"); return result; }
  let x0 = $kava_item(xs, (0), "`[]`", "contracts-gaps.kava, line 15, column 19"); if (!($kava_is_i64(x0))) $kava_fail("kava: type x0: i64 failed (contracts-gaps.kava, line 15)");
  if (x0 < 0) x0 = 0;
  { const result = x0; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (contracts-gaps.kava, line 13)"); return result; }
}

// A clause may name a top-level constant: each call reads it as its value.
function positive(n) {
  { const result = n; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (contracts-gaps.kava, line 21)"); return result; }
}

// A top-level constant is that value at every use.
function steps() {
  { const result = $kava_i64(positive(STEP) + positive(TWICE), "`+`", "contracts-gaps.kava, line 27, column 25"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (contracts-gaps.kava, line 26)"); return result; }
}

function byte(b) {
  { const result = b; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (contracts-gaps.kava, line 30)"); return result; }
}

// `d & 255` is a byte whatever `d` is, and `divTrunc` by a positive constant
// divides the interval.
function low_bytes(ds) {
  let total = 0; if (!($kava_is_i32(total))) $kava_fail("kava: type total: i32 failed (contracts-gaps.kava, line 37)");
  for (const d of ds) total = $kava_i32(total + ( $kava_i32(byte(d & 255) + byte($kava_div_i32(d & 1023, 4, "`divTrunc`", "contracts-gaps.kava, line 38, column 53")), "`+`", "contracts-gaps.kava, line 38, column 46")), "`+=`", "contracts-gaps.kava, line 38, column 29");
  { const result = total; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (contracts-gaps.kava, line 36)"); return result; }
}

console.log(gap(3, 7), first_clipped([-5, 2]), first_clipped([9]), steps(), low_bytes([$kava_i32(256 + 7, "`+`", "contracts-gaps.kava, line 42, column 102"), -1]));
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
