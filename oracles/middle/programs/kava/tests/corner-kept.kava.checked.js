// Chains of sums a compare ends that keep their range tests in line
// (x86/roc/TypedLowering.roc, `compared_chain` and `chain_moved`): an
// added slot as wide as an i64 (past the bound), an added slot written
// between its `+` and the compare (an assignment, not the declared and
// read-back shape), the sum written back into an added slot, a `<=`
// compare, and a string's `.length`. Each prints what checked mode does,
// its last line its trap.
function wide(xs, n, w, a) {
  const t = $kava_i64($kava_i64(n * w, "`*`", "corner-kept.kava, line 9, column 20") + a, "`+`", "corner-kept.kava, line 9, column 24"); if (!($kava_is_i64(t))) $kava_fail("kava: type t: i64 failed (corner-kept.kava, line 9)");
  if (t < xs.length) { const result = t; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (corner-kept.kava, line 8)"); return result; }
  { const result = -1; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (corner-kept.kava, line 8)"); return result; }
}
function written(xs, n, w, a) {
  let b = a; if (!($kava_is_i64(b))) $kava_fail("kava: type b: i64 failed (corner-kept.kava, line 14)");
  const t = $kava_i64($kava_i64(n * w, "`*`", "corner-kept.kava, line 15, column 20") + b, "`+`", "corner-kept.kava, line 15, column 24"); if (!($kava_is_i64(t))) $kava_fail("kava: type t: i64 failed (corner-kept.kava, line 15)");
  b = 0;
  if (t < xs.length) { const result = $kava_i64(t + b, "`+`", "corner-kept.kava, line 17, column 31"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (corner-kept.kava, line 13)"); return result; }
  { const result = -1; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (corner-kept.kava, line 13)"); return result; }
}
function back(xs, n, w, a) {
  let b = a; if (!($kava_is_i64(b))) $kava_fail("kava: type b: i64 failed (corner-kept.kava, line 21)");
  b = $kava_i64($kava_i64(n * w, "`*`", "corner-kept.kava, line 22, column 9") + b, "`+`", "corner-kept.kava, line 22, column 13");
  if (b < xs.length) { const result = b; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (corner-kept.kava, line 20)"); return result; }
  { const result = -1; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (corner-kept.kava, line 20)"); return result; }
}
function most(xs, n, w, a) {
  const t = $kava_i64($kava_i64(n * w, "`*`", "corner-kept.kava, line 27, column 20") + a, "`+`", "corner-kept.kava, line 27, column 24"); if (!($kava_is_i64(t))) $kava_fail("kava: type t: i64 failed (corner-kept.kava, line 27)");
  if (t <= xs.length) { const result = t; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (corner-kept.kava, line 26)"); return result; }
  { const result = -1; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (corner-kept.kava, line 26)"); return result; }
}
function text(s, n, w, a) {
  const t = $kava_i64($kava_i64(n * w, "`*`", "corner-kept.kava, line 32, column 20") + a, "`+`", "corner-kept.kava, line 32, column 24"); if (!($kava_is_i64(t))) $kava_fail("kava: type t: i64 failed (corner-kept.kava, line 32)");
  if (t < s.length) { const result = t; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (corner-kept.kava, line 31)"); return result; }
  { const result = -1; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (corner-kept.kava, line 31)"); return result; }
}
const xs = [true, false, true]; if (!((Array.isArray(xs) && xs.every(($kava_item_1) => typeof $kava_item_1 === "boolean")))) $kava_fail("kava: type xs: boolean[] failed (corner-kept.kava, line 36)");
console.log(wide(xs, 1, 1, 1));
console.log(wide(xs, 1, 1, 9007199254740990));
console.log(written(xs, 1, 1, 1));
console.log(written(xs, 1, 2, -3));
console.log(back(xs, 1, 1, 1));
console.log(back(xs, 2, 2, -2));
console.log(most(xs, 1, 2, 1));
console.log(most(xs, 2, 2, 0));
console.log(text("abc", 1, 1, 0));
console.log(text("abc", 2, 2, 0));
console.log(most(xs, 1000000000, 1000000000, 0));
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
