// Objects that never leave the function that made them (js-x86's escape
// facts prove their literals `Local`) are scalar replaced: each field a wasm
// local, the object never allocated. `point` is small enough to be put in
// line, so its literal is the loop's own; `area`'s and `q`'s are local to
// begin with. Fields of numbers, booleans and strings.
function area(w, h) {
  const r = { w: w, h: h }; if (!(($kava_is_record(r, ["w", "h"]) && $kava_is_i32(r.w) && $kava_is_i32(r.h)))) $kava_fail("kava: type r: { w: i32, h: i32 } failed (object-scalar.kava, line 7)");
  { const result = $kava_i32(r.w * r.h, "`*`", "object-scalar.kava, line 8, column 14"); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (object-scalar.kava, line 6)"); return result; }
}

function point(x, y) {
  { const result = { x: x, y: y }; if (!(($kava_is_record(result, ["x", "y"]) && $kava_is_i32(result.x) && $kava_is_i32(result.y)))) $kava_fail("kava: type result: { x: i32, y: i32 } failed (object-scalar.kava, line 11)"); return result; }
}

let total = 0; if (!(typeof total === "number")) $kava_fail("kava: type total: number failed (object-scalar.kava, line 15)");
let names = ""; if (!(typeof names === "string")) $kava_fail("kava: type names: string failed (object-scalar.kava, line 16)");
for (let i = 0; i < 100; (i = $kava_i32(i + 1, "`++`", "object-scalar.kava, line 17, column 32"), i - 1)) {
  const p = point(i, $kava_i32(i + 1, "`+`", "object-scalar.kava, line 18, column 44")); if (!(($kava_is_record(p, ["x", "y"]) && $kava_is_i32(p.x) && $kava_is_i32(p.y)))) $kava_fail("kava: type p: { x: i32, y: i32 } failed (object-scalar.kava, line 18)");
  const q = { x: $kava_i32(p.x * 2, "`*`", "object-scalar.kava, line 19, column 72"), y: (p.y) - 0.5, on: $kava_rem_i32(i , 2, "`%`", "object-scalar.kava, line 19, column 107") === 0, name: "q" }; if (!(($kava_is_record(q, ["x", "y", "on", "name"]) && $kava_is_i32(q.x) && typeof q.y === "number" && typeof q.on === "boolean" && typeof q.name === "string"))) $kava_fail("kava: type q: { x: i32, y: number, on: boolean, name: string } failed (object-scalar.kava, line 19)");
  if (q.on) {
    total = total + (q.x);
  } else {
    total = total + q.y;
  }
  if (i < 3) names = names + q.name + i;
  total = total + (area(i, 3));
}
console.log(total, names);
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
