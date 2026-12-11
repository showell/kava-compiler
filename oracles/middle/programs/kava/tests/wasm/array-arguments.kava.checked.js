// Arrays passed to functions and returned, and a function that answers
// a boolean: the shapes nibble.js calls with.
function sum(items) {
  let t = 0; if (!(typeof t === "number")) $kava_fail("kava: type t: number failed (array-arguments.kava, line 4)");
  for (const x of items) t = t + x;
  { const result = t; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (array-arguments.kava, line 3)"); return result; }
}
function has(items, wanted) {
  for (let i = 0; i < items.length; (i = $kava_i64(i + 1, "`++`", "array-arguments.kava, line 9, column 43"), i - 1)) {
    if ($kava_item(items, (i), "`[]`", "array-arguments.kava, line 10, column 14") === wanted) { const result = true; if (!(typeof result === "boolean")) $kava_fail("kava: type result: boolean failed (array-arguments.kava, line 8)"); return result; }
  }
  { const result = false; if (!(typeof result === "boolean")) $kava_fail("kava: type result: boolean failed (array-arguments.kava, line 8)"); return result; }
}
function filled(items, count) {
  for (let i = 0; i < count; (i = $kava_i32(i + 1, "`++`", "array-arguments.kava, line 15, column 36"), i - 1)) items.push((i));
  { const result = items; if (!((Array.isArray(result) && result.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type result: number[] failed (array-arguments.kava, line 14)"); return result; }
}
function scale(items, k) {
  let i = 0; if (!($kava_is_i64(i))) $kava_fail("kava: type i: i64 failed (array-arguments.kava, line 19)");
  for (const x of items) {
    $kava_slot(items, (i), "`[]`", "array-arguments.kava, line 21, column 10").item = x * k;
    (i = $kava_i64(i + 1, "`++`", "array-arguments.kava, line 22, column 6"), i - 1);
  }
  { const result = items.length; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (array-arguments.kava, line 18)"); return result; }
}
function main() {
  const places = [1024, 256, 64, 16, 4, 1]; if (!((Array.isArray(places) && places.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type places: number[] failed (array-arguments.kava, line 27)");
  console.log($kava_edge_sum(sum)(places), $kava_edge_has(has)(places, 64) ? "has 64" : "no 64", $kava_edge_has(has)(places, 65) ? "has 65" : "no 65");
  const made = $kava_edge_filled(filled)([], 10); if (!((Array.isArray(made) && made.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type made: number[] failed (array-arguments.kava, line 29)");
  console.log(made.length, $kava_edge_sum(sum)(made), $kava_edge_sum(sum)($kava_edge_filled(filled)(made, 3)));
  console.log($kava_edge_scale(scale)(places, 0.5), $kava_item(places, (0), "`[]`", "array-arguments.kava, line 31, column 41"), $kava_item(places, (5), "`[]`", "array-arguments.kava, line 31, column 52"));
  if ($kava_edge_has(has)(made, 9)) console.log("found 9");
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
function $kava_edge_sum(f) {
  return (...$kava_a) => { if (!((Array.isArray($kava_a[0]) && $kava_a[0].every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type items: number[] failed (array-arguments.kava, line 3)"); return f(...$kava_a); };
}
function $kava_edge_has(f) {
  return (...$kava_a) => { if (!((Array.isArray($kava_a[0]) && $kava_a[0].every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type items: number[] failed (array-arguments.kava, line 8)"); if (!(typeof $kava_a[1] === "number")) $kava_fail("kava: type wanted: number failed (array-arguments.kava, line 8)"); return f(...$kava_a); };
}
function $kava_edge_filled(f) {
  return (...$kava_a) => { if (!((Array.isArray($kava_a[0]) && $kava_a[0].every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type items: number[] failed (array-arguments.kava, line 14)"); if (!($kava_is_i32($kava_a[1]))) $kava_fail("kava: type count: i32 failed (array-arguments.kava, line 14)"); return f(...$kava_a); };
}
function $kava_edge_scale(f) {
  return (...$kava_a) => { if (!((Array.isArray($kava_a[0]) && $kava_a[0].every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type items: number[] failed (array-arguments.kava, line 18)"); if (!(typeof $kava_a[1] === "number")) $kava_fail("kava: type k: number failed (array-arguments.kava, line 18)"); return f(...$kava_a); };
}
