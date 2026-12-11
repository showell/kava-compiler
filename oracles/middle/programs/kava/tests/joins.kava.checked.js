// A typed array, or an array of records, meets one of its own type at
// `||`, `?:` and `??`, so what each gives keeps the type and its stores are
// held: the near misses of refused/join-*.kava. A place's type is given to
// a fresh `[]` on a side of `?:` and of `||`, and a local typed where it is
// declared joins.
const xs = [true, false]; if (!((Array.isArray(xs) && xs.every(($kava_item_1) => typeof $kava_item_1 === "boolean")))) $kava_fail("kava: type xs: boolean[] failed (joins.kava, line 6)");
const none = []; if (!((Array.isArray(none) && none.every(($kava_item_1) => typeof $kava_item_1 === "boolean")))) $kava_fail("kava: type none: boolean[] failed (joins.kava, line 7)");
const ys = xs || none;
$kava_slot(ys, (0), "`[]`", "joins.kava, line 9, column 3").item = false;
const zs = xs.length > 1 ? xs : []; if (!((Array.isArray(zs) && zs.every(($kava_item_1) => typeof $kava_item_1 === "boolean")))) $kava_fail("kava: type zs: boolean[] failed (joins.kava, line 10)");
$kava_slot(zs, (1), "`[]`", "joins.kava, line 11, column 3").item = true;
const ws = xs || []; if (!((Array.isArray(ws) && ws.every(($kava_item_1) => typeof $kava_item_1 === "boolean")))) $kava_fail("kava: type ws: boolean[] failed (joins.kava, line 12)");
let u = []; if (!((Array.isArray(u) && u.every(($kava_item_1) => typeof $kava_item_1 === "boolean")))) $kava_fail("kava: type u: boolean[] failed (joins.kava, line 13)");
const vs = xs.length > 5 ? u : xs;
console.log(ws.length, vs.length);
const rs = [{ a: 1 }]; if (!((Array.isArray(rs) && rs.every(($kava_item_1) => ($kava_is_record($kava_item_1, ["a"]) && $kava_is_i64($kava_item_1.a)))))) $kava_fail("kava: type rs: { a: i64 }[] failed (joins.kava, line 16)");
const others = [{ a: 5 }]; if (!((Array.isArray(others) && others.every(($kava_item_1) => ($kava_is_record($kava_item_1, ["a"]) && $kava_is_i64($kava_item_1.a)))))) $kava_fail("kava: type others: { a: i64 }[] failed (joins.kava, line 17)");
const qs = rs ?? others;
$kava_slot(qs, (0), "`[]`", "joins.kava, line 19, column 3").item = { a: 2 };
const n = 3; if (!($kava_is_i64(n))) $kava_fail("kava: type n: i64 failed (joins.kava, line 20)");
const k = $kava_item(xs, (1), "`[]`", "joins.kava, line 21, column 13") ? n : 4;
for (const c of xs) {
  if (c) console.log("yes"); else console.log("no");
}
console.log($kava_item(rs, (0), "`[]`", "joins.kava, line 25, column 15").a, k);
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
