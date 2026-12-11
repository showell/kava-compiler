// A claimed array's length walked by name: in a difference, in a sum held
// by a local, alone, and passed to a callee, each traced to the claim's
// `ys.length`.
function difference(ys) /* cost linear(ys.length) */ {
  let count = 0; if (!($kava_is_i64(count))) $kava_fail("kava: type count: i64 failed (array_length.kava, line 5)");
  for (let j = 0; j < $kava_i64(ys.length - 0, "`-`", "array_length.kava, line 6, column 38"); (j = $kava_i64(j + 1, "`++`", "array_length.kava, line 6, column 44"), j - 1)) (count = $kava_i64(count + 1, "`++`", "array_length.kava, line 6, column 53"), count - 1);
  { const result = count; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (array_length.kava, line 4)"); return result; }
}

function $kava_size_difference(n) {
  return [Array.from({ length: n }, (_, i) => i)];
}

function sum(ys) /* cost linear(ys.length) */ {
  let count = 0; if (!($kava_is_i64(count))) $kava_fail("kava: type count: i64 failed (array_length.kava, line 15)");
  const k = $kava_i64(1 + ys.length, "`+`", "array_length.kava, line 16, column 15");
  for (let j = 0; j < k; (j = $kava_i64(j + 1, "`++`", "array_length.kava, line 17, column 32"), j - 1)) (count = $kava_i64(count + 1, "`++`", "array_length.kava, line 17, column 41"), count - 1);
  { const result = count; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (array_length.kava, line 14)"); return result; }
}

function $kava_size_sum(n) {
  return [Array.from({ length: n }, (_, i) => i)];
}

function bound(ys) /* cost linear(ys.length) */ {
  let count = 0; if (!($kava_is_i64(count))) $kava_fail("kava: type count: i64 failed (array_length.kava, line 26)");
  for (let j = 0; j < ys.length; (j = $kava_i64(j + 1, "`++`", "array_length.kava, line 27, column 40"), j - 1)) (count = $kava_i64(count + 1, "`++`", "array_length.kava, line 27, column 49"), count - 1);
  { const result = count; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (array_length.kava, line 25)"); return result; }
}

function $kava_size_bound(n) {
  return [Array.from({ length: n }, (_, i) => i)];
}

function scan(k) /* cost linear(k) */ {
  let count = 0; if (!($kava_is_i64(count))) $kava_fail("kava: type count: i64 failed (array_length.kava, line 36)");
  for (let j = 0; j < k; (j = $kava_i64(j + 1, "`++`", "array_length.kava, line 37, column 32"), j - 1)) (count = $kava_i64(count + 1, "`++`", "array_length.kava, line 37, column 41"), count - 1);
  { const result = count; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (array_length.kava, line 35)"); return result; }
}

function $kava_size_scan(n) {
  return [n];
}

function passed(ys) /* cost linear(ys.length) */ {
  { const result = scan(ys.length); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (array_length.kava, line 45)"); return result; }
}

function $kava_size_passed(n) {
  return [Array.from({ length: n }, (_, i) => i)];
}

console.log(difference([5]), sum([5]), bound([5]), passed([5]));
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
