// Expression-bodied arrows with a result type: checked mode wraps each
// body in a block for its result's check, around a trap's call that starts
// or ends it (`(): boolean => a[1] > 15` was written `$kava_item({ ...`).
const a = [10, 20, 30]; if (!((Array.isArray(a) && a.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type a: number[] failed (arrow-results.kava, line 4)");
const f = () => {  const result = ($kava_item(a, (1), "`[]`", "arrow-results.kava, line 5, column 27") > 15); if (!(typeof result === "boolean")) $kava_fail("kava: type result: boolean failed (arrow-results.kava, line 5)"); return result; };
const at = (i) => { if (!($kava_is_i32(i))) $kava_fail("kava: type i: i32 failed (arrow-results.kava, line 6)"); const result = ($kava_item(a, (i), "`[]`", "arrow-results.kava, line 6, column 33")); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (arrow-results.kava, line 6)"); return result; };
const pair = (i, j) => { if (!($kava_is_i32(i))) $kava_fail("kava: type i: i32 failed (arrow-results.kava, line 7)"); if (!($kava_is_i32(j))) $kava_fail("kava: type j: i32 failed (arrow-results.kava, line 7)"); const result = ($kava_item(a, (i), "`[]`", "arrow-results.kava, line 7, column 43") + $kava_item(a, (j), "`[]`", "arrow-results.kava, line 7, column 50")); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (arrow-results.kava, line 7)"); return result; };
const boxed = (i) => { if (!($kava_is_i32(i))) $kava_fail("kava: type i: i32 failed (arrow-results.kava, line 8)"); const result = (({ v: $kava_item(a, (i), "`[]`", "arrow-results.kava, line 8, column 49") })); if (!(($kava_is_record(result, ["v"]) && typeof result.v === "number"))) $kava_fail("kava: type result: { v: number } failed (arrow-results.kava, line 8)"); return result; };
const outer = (i) => { if (!($kava_is_i32(i))) $kava_fail("kava: type i: i32 failed (arrow-results.kava, line 9)"); const result = ($kava_item(a, (i), "`[]`", "arrow-results.kava, line 9, column 36") + at(0)); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (arrow-results.kava, line 9)"); return result; };
const counts = new Map(); if (!((counts instanceof Map && Array.from(counts).every(([$kava_key_1, $kava_value_1]) => typeof $kava_key_1 === "string" && typeof $kava_value_1 === "number")))) $kava_fail("kava: type counts: Map<string, number> failed (arrow-results.kava, line 10)");
counts.set("x", 5);
const held = () => {  const result = ($kava_held(counts.get("x"), "`get`", "arrow-results.kava, line 12, column 35")); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (arrow-results.kava, line 12)"); return result; };
console.log(f(), at(2), pair(0, 1), boxed(1).v, outer(2), held());
const k = (x) => { if (!($kava_is_i32(x))) $kava_fail("kava: type x: i32 failed (arrow-results.kava, line 14)");
  const inner = () => {  const result = ($kava_item(a, (x), "`[]`", "arrow-results.kava, line 15, column 32")); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (arrow-results.kava, line 15)"); return result; };
  { const result = inner(); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (arrow-results.kava, line 14)"); return result; }
};
console.log(k(0));
console.log(at(3));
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
