// `for ... of` over typed arrays (x86/ARRAY_LAYOUTS.md, slice W1b): an
// `i64[]` walked while the walk pushes to it (node walks the pushed items
// too, as the step reads the length anew), one walked while each item
// passes the array on to a function, and a `boolean[]` walked beside them.
// js-x86 keeps both layouts walked (x86/ARRAY_LAYOUTS.md, §4a): the pushed
// `i64[]` leaves its literal's hull, so the program is lowered under the
// weaker rule, its words of the whole i64 range. It prints what node
// prints.
function count_below(items, limit) {
  let n = 0; if (!($kava_is_i64(n))) $kava_fail("kava: type n: i64 failed (words-for-of.kava, line 10)");
  for (const x of items) {
    if (x < limit) n = $kava_i64(n + 1, "`+`", "words-for-of.kava, line 12, column 26");
  }
  { const result = n; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (words-for-of.kava, line 9)"); return result; }
}
function main() {
  const grown = [1, 2, 3]; if (!((Array.isArray(grown) && grown.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type grown: i64[] failed (words-for-of.kava, line 17)");
  let seen = 0; if (!($kava_is_i64(seen))) $kava_fail("kava: type seen: i64 failed (words-for-of.kava, line 18)");
  for (const x of grown) {
    seen = $kava_i64(seen + x, "`+`", "words-for-of.kava, line 20, column 17");
    if (x < 3) grown.push($kava_i64(x + 10, "`+`", "words-for-of.kava, line 21, column 29"));
  }
  console.log(seen, grown.length, $kava_item(grown, (3), "`[]`", "words-for-of.kava, line 23, column 40"), $kava_item(grown, (4), "`[]`", "words-for-of.kava, line 23, column 50"));
  const values = [5, -9007199254740991, 9007199254740991, 0]; if (!((Array.isArray(values) && values.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type values: i64[] failed (words-for-of.kava, line 24)");
  let below = 0; if (!($kava_is_i64(below))) $kava_fail("kava: type below: i64 failed (words-for-of.kava, line 25)");
  for (const x of values) below = $kava_i64(below + count_below(values, x), "`+`", "words-for-of.kava, line 26, column 41");
  console.log(below, values.length);
  const flags = [true, false, true, true]; if (!((Array.isArray(flags) && flags.every(($kava_item_1) => typeof $kava_item_1 === "boolean")))) $kava_fail("kava: type flags: boolean[] failed (words-for-of.kava, line 28)");
  let on = 0; if (!($kava_is_i64(on))) $kava_fail("kava: type on: i64 failed (words-for-of.kava, line 29)");
  for (const f of flags) {
    if (f) on = $kava_i64(on + 1, "`+`", "words-for-of.kava, line 31, column 20");
  }
  console.log(on, flags.length, $kava_item(flags, (1), "`[]`", "words-for-of.kava, line 33, column 38"));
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
