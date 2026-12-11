// Object literals holding each kind a field holds, read back: numbers,
// booleans, strings, arrays of numbers and objects, and a key written
// twice, which keeps its first place and its last value.
const point = { x: 3, y: -0.5 }; if (!(($kava_is_record(point, ["x", "y"]) && typeof point.x === "number" && typeof point.y === "number"))) $kava_fail("kava: type point: { x: number, y: number } failed (object-literal.kava, line 4)");
console.log(point.x, point.y, point.x * point.y);
const flags = { on: true, off: false }; if (!(($kava_is_record(flags, ["on", "off"]) && typeof flags.on === "boolean" && typeof flags.off === "boolean"))) $kava_fail("kava: type flags: { on: boolean, off: boolean } failed (object-literal.kava, line 6)");
if (flags.on) console.log("on");
if (!flags.off) console.log("not off");
console.log(flags.on === true ? "same" : "not", flags.off === flags.on ? "same" : "not");
const named = { name: "ada", empty: "" }; if (!(($kava_is_record(named, ["name", "empty"]) && typeof named.name === "string" && typeof named.empty === "string"))) $kava_fail("kava: type named: { name: string, empty: string } failed (object-literal.kava, line 10)");
console.log(named.name, named.name.length, named.empty.length, named.name + "!");
const st = { items: [1, 2, 3], none: [] }; if (!(($kava_is_record(st, ["items", "none"]) && (Array.isArray(st.items) && st.items.every(($kava_item_1) => $kava_is_i32($kava_item_1))) && (Array.isArray(st.none) && st.none.every(($kava_item_1) => $kava_is_i32($kava_item_1)))))) $kava_fail("kava: type st: { items: i32[], none: i32[] } failed (object-literal.kava, line 12)");
console.log(st.items.length, $kava_item(st.items, (2), "`[]`", "object-literal.kava, line 13, column 38"), st.none.length);
const outer = { inner: { depth: 2, deeper: { depth: 3 } }, depth: 1 }; if (!(($kava_is_record(outer, ["inner", "depth"]) && ($kava_is_record(outer.inner, ["depth", "deeper"]) && $kava_is_i32(outer.inner.depth) && ($kava_is_record(outer.inner.deeper, ["depth"]) && $kava_is_i32(outer.inner.deeper.depth))) && $kava_is_i32(outer.depth)))) $kava_fail("kava: type outer: { inner: { depth: i32, deeper: { depth: i32 } }, depth: i32 } failed (object-literal.kava, line 14)");
console.log(outer.depth, outer.inner.depth, outer.inner.deeper.depth);
const twice = { a: 1, b: 2, a: 3 }; if (!(($kava_is_record(twice, ["a", "b"]) && $kava_is_i32(twice.a) && $kava_is_i32(twice.b)))) $kava_fail("kava: type twice: { a: i32, b: i32 } failed (object-literal.kava, line 16)");
console.log(twice.a, twice.b);
const empty = {}; if (!(($kava_is_record(empty, [])))) $kava_fail("kava: type empty: {} failed (object-literal.kava, line 18)");
if (empty) console.log("an empty object is truthy");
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
