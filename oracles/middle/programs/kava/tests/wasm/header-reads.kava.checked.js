// Array headers read once (wasm/roc/HeaderLocals.roc): a function that only
// reads its array's items and length reads its header once; ones that push,
// store, reassign the array or pass it on keep their reloads, and each sees
// the array as it is after its own change, as do near misses: a
// reassignment after the loop, one in a branch never taken, and a copy
// reassigned.
function total(a) {
  let s = 0; if (!($kava_is_i64(s))) $kava_fail("kava: type s: i64 failed (header-reads.kava, line 8)");
  for (let i = 0; i < a.length; (i = $kava_i64(i + 1, "`++`", "header-reads.kava, line 9, column 39"), i - 1)) s = $kava_i64(s + $kava_item(a, (i), "`[]`", "header-reads.kava, line 9, column 52"), "`+`", "header-reads.kava, line 9, column 49");
  { const result = s; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (header-reads.kava, line 7)"); return result; }
}
function grown(a) {
  let s = 0; if (!($kava_is_i64(s))) $kava_fail("kava: type s: i64 failed (header-reads.kava, line 13)");
  for (let i = 0; i < 3; (i = $kava_i64(i + 1, "`++`", "header-reads.kava, line 14, column 32"), i - 1)) {
    a.push(i);
    s = $kava_i64($kava_i64(s + a.length, "`+`", "header-reads.kava, line 16, column 11") + $kava_item(a, ($kava_i64(a.length - 1, "`-`", "header-reads.kava, line 16, column 35")), "`[]`", "header-reads.kava, line 16, column 25"), "`+`", "header-reads.kava, line 16, column 22");
  }
  { const result = s; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (header-reads.kava, line 12)"); return result; }
}
function stored(a) {
  let s = 0; if (!($kava_is_i64(s))) $kava_fail("kava: type s: i64 failed (header-reads.kava, line 21)");
  for (let i = 0; i < a.length; (i = $kava_i64(i + 1, "`++`", "header-reads.kava, line 22, column 39"), i - 1)) {
    $kava_slot(a, (i), "`[]`", "header-reads.kava, line 23, column 6").item = $kava_i64($kava_item(a, (i), "`[]`", "header-reads.kava, line 23, column 13") * 2, "`*`", "header-reads.kava, line 23, column 17");
    s = $kava_i64(s + $kava_item(a, (i), "`[]`", "header-reads.kava, line 24, column 14"), "`+`", "header-reads.kava, line 24, column 11");
  }
  { const result = s; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (header-reads.kava, line 20)"); return result; }
}
function swapped(a, b) {
  let s = 0; if (!($kava_is_i64(s))) $kava_fail("kava: type s: i64 failed (header-reads.kava, line 29)");
  for (let i = 0; i < 2; (i = $kava_i64(i + 1, "`++`", "header-reads.kava, line 30, column 32"), i - 1)) {
    s = $kava_i64($kava_i64(s + a.length, "`+`", "header-reads.kava, line 31, column 11") + $kava_item(a, (0), "`[]`", "header-reads.kava, line 31, column 25"), "`+`", "header-reads.kava, line 31, column 22");
    a = b;
  }
  { const result = s; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (header-reads.kava, line 28)"); return result; }
}
function passed(a) {
  let s = 0; if (!($kava_is_i64(s))) $kava_fail("kava: type s: i64 failed (header-reads.kava, line 37)");
  for (let i = 0; i < 2; (i = $kava_i64(i + 1, "`++`", "header-reads.kava, line 38, column 32"), i - 1)) s = $kava_i64($kava_i64(s + grown(a), "`+`", "header-reads.kava, line 38, column 42") + a.length, "`+`", "header-reads.kava, line 38, column 53");
  { const result = s; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (header-reads.kava, line 36)"); return result; }
}
function after(a, b) {
  let s = 0; if (!($kava_is_i64(s))) $kava_fail("kava: type s: i64 failed (header-reads.kava, line 42)");
  for (let i = 0; i < 2; (i = $kava_i64(i + 1, "`++`", "header-reads.kava, line 43, column 32"), i - 1)) s = $kava_i64($kava_i64(s + a.length, "`+`", "header-reads.kava, line 43, column 42") + $kava_item(a, (1), "`[]`", "header-reads.kava, line 43, column 56"), "`+`", "header-reads.kava, line 43, column 53");
  a = b;
  { const result = $kava_i64(s + a.length, "`+`", "header-reads.kava, line 45, column 12"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (header-reads.kava, line 41)"); return result; }
}
function untaken(a, b) {
  let s = 0; if (!($kava_is_i64(s))) $kava_fail("kava: type s: i64 failed (header-reads.kava, line 48)");
  for (let i = 0; i < a.length; (i = $kava_i64(i + 1, "`++`", "header-reads.kava, line 49, column 39"), i - 1)) {
    s = $kava_i64(s + $kava_item(a, (i), "`[]`", "header-reads.kava, line 50, column 14"), "`+`", "header-reads.kava, line 50, column 11");
    if (s > 1000) a = b;
  }
  { const result = $kava_i64(s + a.length, "`+`", "header-reads.kava, line 53, column 12"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (header-reads.kava, line 47)"); return result; }
}
function copied(a, b) {
  let c = a; if (!((Array.isArray(c) && c.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type c: i64[] failed (header-reads.kava, line 56)");
  let s = 0; if (!($kava_is_i64(s))) $kava_fail("kava: type s: i64 failed (header-reads.kava, line 57)");
  for (let i = 0; i < 2; (i = $kava_i64(i + 1, "`++`", "header-reads.kava, line 58, column 32"), i - 1)) {
    s = $kava_i64($kava_i64(s + c.length, "`+`", "header-reads.kava, line 59, column 11") + $kava_item(c, (0), "`[]`", "header-reads.kava, line 59, column 25"), "`+`", "header-reads.kava, line 59, column 22");
    c = b;
  }
  { const result = $kava_i64(s + a.length, "`+`", "header-reads.kava, line 62, column 12"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (header-reads.kava, line 55)"); return result; }
}
const xs = [1, 2, 3]; if (!((Array.isArray(xs) && xs.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type xs: i64[] failed (header-reads.kava, line 64)");
console.log(total(xs));
console.log(grown(xs), xs.length);
console.log(stored(xs), total(xs));
console.log(swapped([5, 6], [7, 8, 9]));
console.log(passed(xs), xs.length);
console.log(after([1, 2], [3, 4, 5]));
console.log(untaken([1, 2], [3, 4, 5]));
console.log(copied([1, 2], [3, 4, 5]));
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
