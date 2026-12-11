// A typed rest parameter, `...xs: T[]`, is the array of every argument from
// its place on: each argument is held to its item's type, the body reads the
// array (KavaTyping's `filled_parameter`). Its near misses: no argument
// beside one or three, a typed parameter before it, i64 and number
// items, an override whose rest keeps its parent's type, and an untyped
// caller, whose checked build guards the arguments from the rest's place on.
function doubled(...xs) {
  { const result = $kava_i32($kava_i32($kava_item(xs, (0), "`[]`", "rest-parameters.kava, line 8, column 12") * 2, "`*`", "rest-parameters.kava, line 8, column 16") + $kava_to_i32(xs.length, "rest-parameters.kava, line 8, column 22"), "`+`", "rest-parameters.kava, line 8, column 20"); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (rest-parameters.kava, line 7)"); return result; }
}
console.log(doubled(3), doubled(3, 4, 5));

function counted(...xs) {
  { const result = $kava_to_i32(xs.length, "rest-parameters.kava, line 13, column 10"); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (rest-parameters.kava, line 12)"); return result; }
}
console.log(counted(), counted(7));

function after(n, ...xs) {
  { const result = $kava_i32(n + $kava_to_i32(xs.length, "rest-parameters.kava, line 18, column 14"), "`+`", "rest-parameters.kava, line 18, column 12"); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (rest-parameters.kava, line 17)"); return result; }
}
console.log(after(2), after(2, 3, 4));

function total(...xs) {
  let s = 0; if (!($kava_is_i64(s))) $kava_fail("kava: type s: i64 failed (rest-parameters.kava, line 23)");
  for (const x of xs) s = $kava_i64(s + ( x), "`+=`", "rest-parameters.kava, line 24, column 25");
  { const result = s; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (rest-parameters.kava, line 22)"); return result; }
}
console.log(total(1, 2, 3), total(), total(9007199254740991, -9007199254740991));

function sum(...xs) {
  let s = 0; if (!(typeof s === "number")) $kava_fail("kava: type s: number failed (rest-parameters.kava, line 30)");
  for (const x of xs) s += x;
  { const result = s; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (rest-parameters.kava, line 29)"); return result; }
}
console.log(sum(1.5, 2), sum());

class A {
  f(...xs) { if (!((Array.isArray(xs) && xs.every(($kava_item_1) => $kava_is_i32($kava_item_1))))) $kava_fail("kava: type xs: i32[] failed (rest-parameters.kava, line 37)");
    { const result = $kava_i32($kava_item(xs, (0), "`[]`", "rest-parameters.kava, line 38, column 14") * 2, "`*`", "rest-parameters.kava, line 38, column 18"); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (rest-parameters.kava, line 37)"); return result; }
  }
}
class B extends A {
  f(...ys) { if (!((Array.isArray(ys) && ys.every(($kava_item_1) => $kava_is_i32($kava_item_1))))) $kava_fail("kava: type ys: i32[] failed (rest-parameters.kava, line 42)");
    { const result = $kava_i32($kava_item(ys, (0), "`[]`", "rest-parameters.kava, line 43, column 14") * 3, "`*`", "rest-parameters.kava, line 43, column 18"); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (rest-parameters.kava, line 42)"); return result; }
  }
}
function k(a) {
  { const result = a.f(3, 4); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (rest-parameters.kava, line 46)"); return result; }
}
console.log(k(new A()), k(new B()));

function untyped() {
  return $kava_edge_doubled(doubled)(5, 6);
}
console.log(untyped());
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
function $kava_edge_doubled(f) {
  return (...$kava_a) => { if (!((Array.isArray($kava_a.slice(0)) && $kava_a.slice(0).every(($kava_item_1) => $kava_is_i32($kava_item_1))))) $kava_fail("kava: type xs: i32[] failed (rest-parameters.kava, line 7)"); return f(...$kava_a); };
}
