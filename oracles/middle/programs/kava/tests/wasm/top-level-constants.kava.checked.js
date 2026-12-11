// Top-level variables that functions read and nothing changes, held to
// node: number literals, a computed number, a string, an array held in a
// const and pushed to through it, a const shadowed by a parameter, and a
// constant read by a function that another function calls.
const LIMIT = 5; if (!($kava_is_i32(LIMIT))) $kava_fail("kava: type LIMIT: i32 failed (top-level-constants.kava, line 5)");
const TWICE = $kava_i32(LIMIT * 2, "`*`", "top-level-constants.kava, line 6, column 26"); if (!($kava_is_i32(TWICE))) $kava_fail("kava: type TWICE: i32 failed (top-level-constants.kava, line 6)");
const NAME = "fourteen"; if (!(typeof NAME === "string")) $kava_fail("kava: type NAME: string failed (top-level-constants.kava, line 7)");
const PLACES = [1024, 256, 64, 16, 4, 1]; if (!((Array.isArray(PLACES) && PLACES.every(($kava_item_1) => $kava_is_i32($kava_item_1))))) $kava_fail("kava: type PLACES: i32[] failed (top-level-constants.kava, line 8)");
let started = 3; if (!($kava_is_i32(started))) $kava_fail("kava: type started: i32 failed (top-level-constants.kava, line 9)");

function scaled(x) {
  { const result = $kava_i32($kava_i32(x * TWICE, "`*`", "top-level-constants.kava, line 12, column 12") + started, "`+`", "top-level-constants.kava, line 12, column 20"); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (top-level-constants.kava, line 11)"); return result; }
}

function shadowed(LIMIT) {
  { const result = $kava_i32(LIMIT + 1, "`+`", "top-level-constants.kava, line 16, column 16"); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (top-level-constants.kava, line 15)"); return result; }
}

function sum_places() {
  let total = 0; if (!($kava_is_i32(total))) $kava_fail("kava: type total: i32 failed (top-level-constants.kava, line 20)");
  for (const place of PLACES) total = $kava_i32(total + place, "`+`", "top-level-constants.kava, line 21, column 45");
  { const result = total; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (top-level-constants.kava, line 19)"); return result; }
}

function grown() {
  PLACES.push(LIMIT);
  { const result = PLACES.length; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (top-level-constants.kava, line 25)"); return result; }
}

function outer(n) {
  if (n > LIMIT) { const result = scaled(n); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (top-level-constants.kava, line 30)"); return result; }
  { const result = n; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (top-level-constants.kava, line 30)"); return result; }
}

function named() {
  console.log(NAME + " has " + NAME.length + " letters");
}

console.log(scaled(1), shadowed(10), sum_places(), outer(2), outer(7));
console.log(grown(), sum_places(), $kava_item(PLACES, (6), "`[]`", "top-level-constants.kava, line 40, column 42"), LIMIT, TWICE);
named();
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
