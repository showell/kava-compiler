// `+=`, `-=` and `*=` of a typed integer slot (x86/INTEGERS.md, slice 3):
// js-x86 does each in int64 where both sides are Integers, an i64's sums
// up to ±(2^53 - 1) and an i32's to its edges; a product past int64 traps
// by `jo` (trap-integer-product.kava), and each trap has a program of its
// own (trap-compound.kava, trap-append-long.kava). The near misses sit at
// each edge, by a variable, a literal, a call's result and an item read.
function kept(x) {
  { const result = x; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-compound.kava, line 7)"); return result; }
}
function kept32(x) {
  { const result = x; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (integer-compound.kava, line 10)"); return result; }
}
const top = 9007199254740991; if (!($kava_is_i64(top))) $kava_fail("kava: type top: i64 failed (integer-compound.kava, line 13)");

let up = kept($kava_i64(top - 2, "`-`", "integer-compound.kava, line 15, column 24")); if (!($kava_is_i64(up))) $kava_fail("kava: type up: i64 failed (integer-compound.kava, line 15)");
up = $kava_i64(up + ( 1), "`+=`", "integer-compound.kava, line 16, column 4");
up = $kava_i64(up + ( kept(1)), "`+=`", "integer-compound.kava, line 17, column 4");
let down = kept($kava_i64($kava_i64(-top, "`-`", "integer-compound.kava, line 18, column 22") + 2, "`+`", "integer-compound.kava, line 18, column 27")); if (!($kava_is_i64(down))) $kava_fail("kava: type down: i64 failed (integer-compound.kava, line 18)");
down = $kava_i64(down + ( -1), "`+=`", "integer-compound.kava, line 19, column 6");
down = $kava_i64(down - ( kept(1)), "`-=`", "integer-compound.kava, line 20, column 6");
console.log(up, down);

let small = kept32(2147483640); if (!($kava_is_i32(small))) $kava_fail("kava: type small: i32 failed (integer-compound.kava, line 23)");
small = $kava_i32(small + ( 7), "`+=`", "integer-compound.kava, line 24, column 7");
let least = kept32(-2147483641); if (!($kava_is_i32(least))) $kava_fail("kava: type least: i32 failed (integer-compound.kava, line 25)");
least = $kava_i32(least - ( 7), "`-=`", "integer-compound.kava, line 26, column 7");
let squared = kept32(46340); if (!($kava_is_i32(squared))) $kava_fail("kava: type squared: i32 failed (integer-compound.kava, line 27)");
squared = $kava_i32(squared * ( kept32(46340)), "`*=`", "integer-compound.kava, line 28, column 9");
console.log(small, least, squared);

// In a loop, the sum used at once.
const steps = [kept(3), -5, 0, kept($kava_i64(top - 10, "`-`", "integer-compound.kava, line 32, column 48")), $kava_i64($kava_i64(-top, "`-`", "integer-compound.kava, line 32, column 55") + 10, "`+`", "integer-compound.kava, line 32, column 60")]; if (!((Array.isArray(steps) && steps.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type steps: i64[] failed (integer-compound.kava, line 32)");
let total = 0; if (!($kava_is_i64(total))) $kava_fail("kava: type total: i64 failed (integer-compound.kava, line 33)");
let seen = 0; if (!($kava_is_i64(seen))) $kava_fail("kava: type seen: i64 failed (integer-compound.kava, line 34)");
for (let i = 0; i < steps.length; (i = $kava_i64(i + 1, "`++`", "integer-compound.kava, line 35, column 41"), i - 1)) {
  total = $kava_i64(total + ( $kava_item(steps, (i), "`[]`", "integer-compound.kava, line 36, column 17")), "`+=`", "integer-compound.kava, line 36, column 9");
  seen = $kava_i64($kava_i64(seen * 2, "`*`", "integer-compound.kava, line 37, column 15") + $kava_rem_i64(total , 7, "`%`", "integer-compound.kava, line 37, column 27"), "`+`", "integer-compound.kava, line 37, column 19");
}
console.log(total, seen);

// A product kept in int64 and a difference that stays inside.
let product = kept(94906265); if (!($kava_is_i64(product))) $kava_fail("kava: type product: i64 failed (integer-compound.kava, line 42)");
product = $kava_i64(product * ( kept(94906265)), "`*=`", "integer-compound.kava, line 43, column 9");
product = $kava_i64(product - ( kept(9007199136250225)), "`-=`", "integer-compound.kava, line 44, column 9");
let mixed = 6; if (!($kava_is_i64(mixed))) $kava_fail("kava: type mixed: i64 failed (integer-compound.kava, line 45)");
mixed = $kava_i64(mixed + ( (kept32(-7))), "`+=`", "integer-compound.kava, line 46, column 7");
console.log(product, mixed);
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
