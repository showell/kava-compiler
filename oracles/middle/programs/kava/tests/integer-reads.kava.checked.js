// Values kava proves an integer that js-x86 gets as a double's bits, each
// made an Integer where it arrives (x86/INTEGERS.md, §2, slice 3): a
// call's result, an item read of an i64[] or an i32[], a walked item, a
// captured variable's read and a typed Map's `get`. Each is taken to its
// type's edge and used where an Integer's arithmetic decides the answer
// (a product past int64 traps by `jo`, so the near misses sit beside it).
function kept(x) {
  { const result = x; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-reads.kava, line 7)"); return result; }
}
function kept32(x) {
  { const result = x; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (integer-reads.kava, line 10)"); return result; }
}
const top = 9007199254740991; if (!($kava_is_i64(top))) $kava_fail("kava: type top: i64 failed (integer-reads.kava, line 13)");

// A call's result.
console.log($kava_i64(kept(top) - kept(1), "`-`", "integer-reads.kava, line 16, column 25"), $kava_i64(kept($kava_i64(-top, "`-`", "integer-reads.kava, line 16, column 43")) + kept(1), "`+`", "integer-reads.kava, line 16, column 49"), $kava_i64(kept(94906265) * kept(94906265), "`*`", "integer-reads.kava, line 16, column 77"));
console.log($kava_i32(kept32(46340) * kept32(46340), "`*`", "integer-reads.kava, line 17, column 29"), $kava_rem_i32(kept32(-2147483648) , kept32(-1), "`%`", "integer-reads.kava, line 17, column 68"), $kava_div_i64(kept(-7), kept(2), "`divTrunc`", "integer-reads.kava, line 17, column 84"));

// Item reads, at both edges, and a sum that stays inside.
const wide = [top, $kava_i64(-top, "`-`", "integer-reads.kava, line 20, column 27"), 0, 1, -1]; if (!((Array.isArray(wide) && wide.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type wide: i64[] failed (integer-reads.kava, line 20)");
console.log($kava_i64($kava_item(wide, (0), "`[]`", "integer-reads.kava, line 21, column 19") - $kava_item(wide, (3), "`[]`", "integer-reads.kava, line 21, column 29"), "`-`", "integer-reads.kava, line 21, column 23"), $kava_i64($kava_item(wide, (1), "`[]`", "integer-reads.kava, line 21, column 40") + $kava_item(wide, (3), "`[]`", "integer-reads.kava, line 21, column 50"), "`+`", "integer-reads.kava, line 21, column 44"), $kava_i64($kava_item(wide, (2), "`[]`", "integer-reads.kava, line 21, column 61") * $kava_item(wide, (4), "`[]`", "integer-reads.kava, line 21, column 71"), "`*`", "integer-reads.kava, line 21, column 65"), $kava_rem_i64($kava_item(wide, (0), "`[]`", "integer-reads.kava, line 21, column 82") , $kava_item(wide, (4), "`[]`", "integer-reads.kava, line 21, column 92"), "`%`", "integer-reads.kava, line 21, column 86"), $kava_floor_div_i64($kava_item(wide, (1), "`[]`", "integer-reads.kava, line 21, column 112"), 2, "`divFloor`", "integer-reads.kava, line 21, column 99"));
const narrow = [2147483647, -2147483648, 46340]; if (!((Array.isArray(narrow) && narrow.every(($kava_item_1) => $kava_is_i32($kava_item_1))))) $kava_fail("kava: type narrow: i32[] failed (integer-reads.kava, line 22)");
console.log($kava_i32($kava_item(narrow, (0), "`[]`", "integer-reads.kava, line 23, column 21") - $kava_item(narrow, (0), "`[]`", "integer-reads.kava, line 23, column 33"), "`-`", "integer-reads.kava, line 23, column 25"), $kava_i32($kava_item(narrow, (2), "`[]`", "integer-reads.kava, line 23, column 46") * $kava_item(narrow, (2), "`[]`", "integer-reads.kava, line 23, column 58"), "`*`", "integer-reads.kava, line 23, column 50"), $kava_div_i32($kava_item(narrow, (1), "`[]`", "integer-reads.kava, line 23, column 80"), 1, "`divTrunc`", "integer-reads.kava, line 23, column 65"), $kava_rem_i32($kava_item(narrow, (1), "`[]`", "integer-reads.kava, line 23, column 97") , 7, "`%`", "integer-reads.kava, line 23, column 101"));

// A walked item.
let total = 0; if (!($kava_is_i64(total))) $kava_fail("kava: type total: i64 failed (integer-reads.kava, line 26)");
for (const item of wide) {
  total = $kava_i64(total + $kava_rem_i64(item , 3, "`%`", "integer-reads.kava, line 28, column 24"), "`+`", "integer-reads.kava, line 28, column 17");
}
let small = 0; if (!($kava_is_i32(small))) $kava_fail("kava: type small: i32 failed (integer-reads.kava, line 30)");
for (const item of narrow) {
  small = $kava_i32(small + $kava_floor_div_i32(item, 65536, "`divFloor`", "integer-reads.kava, line 32, column 19"), "`+`", "integer-reads.kava, line 32, column 17");
}
console.log(total, small);

// A captured variable's read.
function counted() {
  let count = kept($kava_i64(top - 2, "`-`", "integer-reads.kava, line 38, column 29")); if (!($kava_is_i64(count))) $kava_fail("kava: type count: i64 failed (integer-reads.kava, line 38)");
  const bump = () => {
    count = $kava_i64(count + 1, "`+`", "integer-reads.kava, line 40, column 19");
  };
  bump();
  { const result = $kava_i64($kava_i64(count * 1, "`*`", "integer-reads.kava, line 43, column 16") + 0, "`+`", "integer-reads.kava, line 43, column 20"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-reads.kava, line 37)"); return result; }
}
console.log(counted());

// A typed Map's `get`.
const sizes = new Map(); if (!((sizes instanceof Map && Array.from(sizes).every(([$kava_key_1, $kava_value_1]) => typeof $kava_key_1 === "string" && $kava_is_i64($kava_value_1))))) $kava_fail("kava: type sizes: Map<string, i64> failed (integer-reads.kava, line 48)");
sizes.set("big", top);
sizes.set("small", -3);
console.log($kava_i64($kava_held(sizes.get("big"), "`get`", "integer-reads.kava, line 51, column 21") - 1, "`-`", "integer-reads.kava, line 51, column 32"), $kava_rem_i64($kava_held(sizes.get("small"), "`get`", "integer-reads.kava, line 51, column 45") , 2, "`%`", "integer-reads.kava, line 51, column 58"), $kava_floor_div_i64($kava_held(sizes.get("small"), "`get`", "integer-reads.kava, line 51, column 80"), 2, "`divFloor`", "integer-reads.kava, line 51, column 65"));

// Copied back into arrays, an untyped one among them, and printed.
const copied = [$kava_item(wide, (0), "`[]`", "integer-reads.kava, line 54, column 28"), $kava_item(wide, (1), "`[]`", "integer-reads.kava, line 54, column 37"), $kava_i64(kept(0) * kept(-1), "`*`", "integer-reads.kava, line 54, column 50")]; if (!((Array.isArray(copied) && copied.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type copied: i64[] failed (integer-reads.kava, line 54)");
const loose = [$kava_item(wide, (0), "`[]`", "integer-reads.kava, line 55, column 20"), $kava_item(narrow, (1), "`[]`", "integer-reads.kava, line 55, column 31"), kept(0)];
console.log(copied, loose, $kava_item(copied, (2), "`[]`", "integer-reads.kava, line 56, column 46"));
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
