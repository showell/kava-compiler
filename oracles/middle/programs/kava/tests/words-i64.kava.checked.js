// An `i64[]` laid out as 64-bit integers by js-x86 (ItemLayouts' `Words64`,
// x86/ARRAY_LAYOUTS.md's slice W1a): made by literals and by pushes past
// its first room (4) and its doublings, read and written at an index and at
// its length, its `length` after each, passed to a function and returned,
// holding negatives and the ends of an i64's range, ±(2^53 - 1). Its items
// are printed one by one (printing an array whole is slice W2). Every array
// stays in functions' locals, so the program lays them out.
function grown(n) {
  const items = []; if (!((Array.isArray(items) && items.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type items: i64[] failed (words-i64.kava, line 9)");
  for (let i = 0; i < n; (i = $kava_i64(i + 1, "`++`", "words-i64.kava, line 10, column 32"), i - 1)) items.push($kava_i64($kava_i64(i * i, "`*`", "words-i64.kava, line 10, column 49") - 3, "`-`", "words-i64.kava, line 10, column 53"));
  { const result = items; if (!((Array.isArray(result) && result.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type result: i64[] failed (words-i64.kava, line 8)"); return result; }
}
function total(items) {
  let sum = 0; if (!($kava_is_i64(sum))) $kava_fail("kava: type sum: i64 failed (words-i64.kava, line 14)");
  const n = items.length; if (!($kava_is_i64(n))) $kava_fail("kava: type n: i64 failed (words-i64.kava, line 15)");
  for (let i = 0; i < n; (i = $kava_i64(i + 1, "`++`", "words-i64.kava, line 16, column 32"), i - 1)) sum = $kava_i64(sum + $kava_item(items, (i), "`[]`", "words-i64.kava, line 16, column 53"), "`+`", "words-i64.kava, line 16, column 46");
  { const result = sum; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (words-i64.kava, line 13)"); return result; }
}
function main() {
  const empty = []; if (!((Array.isArray(empty) && empty.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type empty: i64[] failed (words-i64.kava, line 20)");
  console.log(empty.length, total(empty));
  const few = [9007199254740991, -9007199254740991, 0, -1]; if (!((Array.isArray(few) && few.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type few: i64[] failed (words-i64.kava, line 22)");
  console.log(few.length, $kava_item(few, (0), "`[]`", "words-i64.kava, line 23, column 30"), $kava_item(few, (1), "`[]`", "words-i64.kava, line 23, column 38"), $kava_item(few, (2), "`[]`", "words-i64.kava, line 23, column 46"), $kava_item(few, (3), "`[]`", "words-i64.kava, line 23, column 54"));
  $kava_slot(few, (2), "`[]`", "words-i64.kava, line 24, column 6").item = 42;
  $kava_slot(few, (few.length), "`[]`", "words-i64.kava, line 25, column 6").item = -7;
  console.log(few.length, $kava_item(few, (2), "`[]`", "words-i64.kava, line 26, column 30"), $kava_item(few, (4), "`[]`", "words-i64.kava, line 26, column 38"), $kava_i64($kava_item(few, (0), "`[]`", "words-i64.kava, line 26, column 46") + $kava_item(few, (1), "`[]`", "words-i64.kava, line 26, column 55"), "`+`", "words-i64.kava, line 26, column 50"));
  const sizes = [3, 4, 5, 8, 9, 33]; if (!((Array.isArray(sizes) && sizes.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type sizes: i64[] failed (words-i64.kava, line 27)");
  let k = 0; if (!($kava_is_i64(k))) $kava_fail("kava: type k: i64 failed (words-i64.kava, line 28)");
  while (k < sizes.length) {
    const n = $kava_item(sizes, (k), "`[]`", "words-i64.kava, line 30, column 25"); if (!($kava_is_i64(n))) $kava_fail("kava: type n: i64 failed (words-i64.kava, line 30)");
    const g = grown(n); if (!((Array.isArray(g) && g.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type g: i64[] failed (words-i64.kava, line 31)");
    console.log(n, g.length, total(g), $kava_item(g, ($kava_i64(n - 1, "`-`", "words-i64.kava, line 32, column 44")), "`[]`", "words-i64.kava, line 32, column 41"), g.push(n), g.length, $kava_item(g, (n), "`[]`", "words-i64.kava, line 32, column 72"));
    k = $kava_i64(k + 1, "`+`", "words-i64.kava, line 33, column 11");
  }
}
main();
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
