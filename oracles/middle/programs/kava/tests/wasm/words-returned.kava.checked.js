// `i64[]`s laid out as words that functions return (the review's shapes
// of 2026-12-08): a literal returned, a typed parameter returned, a
// top-level arrow's answer, a recursive builder, and one of two arrays
// chosen by a conditional and returned.
function mk() {
  { const result = [4, 5]; if (!((Array.isArray(result) && result.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type result: i64[] failed (words-returned.kava, line 5)"); return result; }
}
function id(a) {
  { const result = a; if (!((Array.isArray(result) && result.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type result: i64[] failed (words-returned.kava, line 8)"); return result; }
}
const made = () => {  const result = ([8, 9, 10]); if (!((Array.isArray(result) && result.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type result: i64[] failed (words-returned.kava, line 11)"); return result; };
function build(n) {
  if (n === 0) {
    const e = []; if (!((Array.isArray(e) && e.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type e: i64[] failed (words-returned.kava, line 14)");
    { const result = e; if (!((Array.isArray(result) && result.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type result: i64[] failed (words-returned.kava, line 12)"); return result; }
  }
  const r = build($kava_i64(n - 1, "`-`", "words-returned.kava, line 17, column 28")); if (!((Array.isArray(r) && r.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type r: i64[] failed (words-returned.kava, line 17)");
  r.push($kava_i64(n * 1000000000000, "`*`", "words-returned.kava, line 18, column 12"));
  { const result = r; if (!((Array.isArray(result) && result.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type result: i64[] failed (words-returned.kava, line 12)"); return result; }
}
function pick(c, a, b) {
  { const result = c ? a : b; if (!((Array.isArray(result) && result.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type result: i64[] failed (words-returned.kava, line 21)"); return result; }
}
function main() {
  const xs = mk(); if (!((Array.isArray(xs) && xs.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type xs: i64[] failed (words-returned.kava, line 25)");
  console.log($kava_item(xs, (1), "`[]`", "words-returned.kava, line 26, column 17"), xs.length);
  const ys = id(xs); if (!((Array.isArray(ys) && ys.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type ys: i64[] failed (words-returned.kava, line 27)");
  ys.push(6);
  console.log($kava_item(ys, (2), "`[]`", "words-returned.kava, line 29, column 17"), xs.length);
  const zs = made(); if (!((Array.isArray(zs) && zs.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type zs: i64[] failed (words-returned.kava, line 30)");
  console.log($kava_item(zs, (2), "`[]`", "words-returned.kava, line 31, column 17"), zs.length);
  const b = build(40); if (!((Array.isArray(b) && b.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type b: i64[] failed (words-returned.kava, line 32)");
  console.log(b.length, $kava_item(b, (0), "`[]`", "words-returned.kava, line 33, column 26"), $kava_item(b, (39), "`[]`", "words-returned.kava, line 33, column 32"));
  const h = pick(b.length > 100, b, id([7, 8, 9])); if (!((Array.isArray(h) && h.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type h: i64[] failed (words-returned.kava, line 34)");
  h.push(10);
  console.log($kava_item(h, (3), "`[]`", "words-returned.kava, line 36, column 16"), h.length);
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
