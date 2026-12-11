// Nested loops with `break` and `continue`, a `while` and a `do ... while`.
// The original's `continue outer` is a plain `break` here, which leaves the
// inner loop at the end of the outer loop's body (a labelled `continue` is
// refused in KavaScript); its `break outer` stays.
let total = 0; if (!($kava_is_i32(total))) $kava_fail("kava: type total: i32 failed (nested-loops.kava, line 5)");
outer: for (let i = 0; i < 10; (i = $kava_i32(i + 1, "`++`", "nested-loops.kava, line 6, column 38"), i - 1)) {
  for (let j = 0; j < 10; (j = $kava_i32(j + 1, "`++`", "nested-loops.kava, line 7, column 33"), j - 1)) {
    if (j === i) break;
    if ($kava_i32(i + j, "`+`", "nested-loops.kava, line 9, column 11") > 12) break outer;
    if ($kava_rem_i32(($kava_i32(i * j, "`*`", "nested-loops.kava, line 10, column 12")) , 3, "`%`", "nested-loops.kava, line 10, column 17") === 0) continue;
    total = $kava_i32(total + ( $kava_i32(i * j, "`*`", "nested-loops.kava, line 11, column 16")), "`+=`", "nested-loops.kava, line 11, column 11");
  }
}
console.log(total);
let k = 0; if (!($kava_is_i32(k))) $kava_fail("kava: type k: i32 failed (nested-loops.kava, line 15)");
let steps = 0; if (!($kava_is_i32(steps))) $kava_fail("kava: type steps: i32 failed (nested-loops.kava, line 16)");
while (k < 100) {
  k = $kava_i32($kava_i32(k * 2, "`*`", "nested-loops.kava, line 18, column 9") + 1, "`+`", "nested-loops.kava, line 18, column 13");
  (steps = $kava_i32(steps + 1, "`++`", "nested-loops.kava, line 19, column 8"), steps - 1);
  if (steps > 50) break;
}
console.log(k, steps);
let d = 10; if (!($kava_is_i32(d))) $kava_fail("kava: type d: i32 failed (nested-loops.kava, line 23)");
do {
  d = $kava_i32(d - ( 3), "`-=`", "nested-loops.kava, line 25, column 5");
} while (d > 0);
console.log(d);
let count = 0; if (!($kava_is_i32(count))) $kava_fail("kava: type count: i32 failed (nested-loops.kava, line 28)");
for (let i = 0; i < 20; (i = $kava_i32(i + 1, "`++`", "nested-loops.kava, line 29, column 31"), i - 1)) {
  if ($kava_rem_i32(i , 2, "`%`", "nested-loops.kava, line 30, column 9") === 0 || $kava_rem_i32(i , 5, "`%`", "nested-loops.kava, line 30, column 24") === 0) continue;
  if (i > 3 && i < 9) count = $kava_i32(count + ( 10), "`+=`", "nested-loops.kava, line 31, column 29");
  count = $kava_i32(count + ( 1), "`+=`", "nested-loops.kava, line 32, column 9");
}
console.log(count);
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
