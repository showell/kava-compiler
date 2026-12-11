// Index reads of arrays of scalars: each read's type is the item type, and a
// read outside the array traps (LANGUAGE.md, "Index reads"). The campfire
// port's `pts[3 * i + k]` motivated them (canvas/campfire/FRICTION.md).
function scale(items, k) {
  for (let i = 0; i < items.length; (i = $kava_i32(i + 1, "`++`", "reads.kava, line 5, column 43"), i - 1)) $kava_slot(items, (i), "`[]`", "reads.kava, line 5, column 52").item = $kava_item(items, (i), "`[]`", "reads.kava, line 5, column 63") * k;
  { const result = items; if (!((Array.isArray(result) && result.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type result: number[] failed (reads.kava, line 4)"); return result; }
}
function both(flags) {
  { const result = $kava_item(flags, (0), "`[]`", "reads.kava, line 9, column 15") && $kava_item(flags, (1), "`[]`", "reads.kava, line 9, column 27"); if (!(typeof result === "boolean")) $kava_fail("kava: type result: boolean failed (reads.kava, line 8)"); return result; }
}
function corner(pts, i, k) {
  { const result = $kava_i32($kava_item(pts, ($kava_i32($kava_i32(3 * i, "`*`", "reads.kava, line 12, column 16") + k, "`+`", "reads.kava, line 12, column 20")), "`[]`", "reads.kava, line 12, column 13") + 1, "`+`", "reads.kava, line 12, column 25"); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (reads.kava, line 11)"); return result; }
}
function word(words, at) {
  { const result = $kava_item(words, (at), "`[]`", "reads.kava, line 15, column 15").toUpperCase(); if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (reads.kava, line 14)"); return result; }
}
const big = [9007199254740990, 2]; if (!((Array.isArray(big) && big.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type big: i64[] failed (reads.kava, line 17)");
const total = $kava_i64($kava_i64($kava_item(big, (0), "`[]`", "reads.kava, line 18, column 23") - $kava_item(big, (1), "`[]`", "reads.kava, line 18, column 32"), "`-`", "reads.kava, line 18, column 27") + $kava_item(big, (1), "`[]`", "reads.kava, line 18, column 41"), "`+`", "reads.kava, line 18, column 36"); if (!($kava_is_i64(total))) $kava_fail("kava: type total: i64 failed (reads.kava, line 18)");
console.log(scale([1, 2], 3));
console.log(both([true, false]), both([true, true]));
console.log(corner([1, 2, 3, 4, 5, 6], 1, 2));
console.log(word(["a", "bc"], 1), total);
// A record of fixed fields is read by index too (queens.kava's turns).

const TURNS = [{ name: "same", rot: 0 }, { name: "quarter", rot: 1 }]; if (!((Array.isArray(TURNS) && TURNS.every(($kava_item_1) => ($kava_is_record($kava_item_1, ["name", "rot"]) && typeof $kava_item_1.name === "string" && $kava_is_i32($kava_item_1.rot)))))) $kava_fail("kava: type TURNS: Turn[] failed (reads.kava, line 25)");
const k = 1; if (!($kava_is_i32(k))) $kava_fail("kava: type k: i32 failed (reads.kava, line 26)");
console.log($kava_item(TURNS, (k), "`[]`", "reads.kava, line 27, column 18").name, $kava_i32($kava_item(TURNS, (k), "`[]`", "reads.kava, line 27, column 33").rot + 1, "`+`", "reads.kava, line 27, column 41"));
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
