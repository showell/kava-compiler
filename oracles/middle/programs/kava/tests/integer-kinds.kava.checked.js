// Typed integers js-x86 keeps as integers (x86/INTEGERS.md). Each value
// comes back from a call, so js-x86 knows only its type's range, and each
// operation at the range's edge runs in int64 with its trap's test. These
// are the near misses; each trap has a program of its own
// (trap-integer-*.kava).
function kept(x) {
  { const result = x; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-kinds.kava, line 6)"); return result; }
}
function kept32(x) {
  { const result = x; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (integer-kinds.kava, line 9)"); return result; }
}
const top = kept(9007199254740991); if (!($kava_is_i64(top))) $kava_fail("kava: type top: i64 failed (integer-kinds.kava, line 12)");
const zero = kept(0); if (!($kava_is_i64(zero))) $kava_fail("kava: type zero: i64 failed (integer-kinds.kava, line 13)");
const one = kept(1); if (!($kava_is_i64(one))) $kava_fail("kava: type one: i64 failed (integer-kinds.kava, line 14)");
const half = kept(4503599627370496); if (!($kava_is_i64(half))) $kava_fail("kava: type half: i64 failed (integer-kinds.kava, line 15)");
console.log($kava_i64(top + zero, "`+`", "integer-kinds.kava, line 16, column 17"), $kava_i64($kava_i64(top - one, "`-`", "integer-kinds.kava, line 16, column 29") + one, "`+`", "integer-kinds.kava, line 16, column 35"), $kava_i64(half + ($kava_i64(half - one, "`-`", "integer-kinds.kava, line 16, column 55")), "`+`", "integer-kinds.kava, line 16, column 47"), $kava_i64(-top, "`-`", "integer-kinds.kava, line 16, column 63"), $kava_i64(zero - top, "`-`", "integer-kinds.kava, line 16, column 74"));
const root = kept(94906265); if (!($kava_is_i64(root))) $kava_fail("kava: type root: i64 failed (integer-kinds.kava, line 17)");
console.log($kava_i64(root * root, "`*`", "integer-kinds.kava, line 18, column 18"), $kava_i64($kava_i64(-root, "`-`", "integer-kinds.kava, line 18, column 26") * root, "`*`", "integer-kinds.kava, line 18, column 32"));
let product = kept(3); if (!($kava_is_i64(product))) $kava_fail("kava: type product: i64 failed (integer-kinds.kava, line 19)");
product = $kava_i64(product * ( root), "`*=`", "integer-kinds.kava, line 20, column 9");
product = $kava_i64(product - ( one), "`-=`", "integer-kinds.kava, line 21, column 9");
console.log(product);
const small = kept32(46340); if (!($kava_is_i32(small))) $kava_fail("kava: type small: i32 failed (integer-kinds.kava, line 23)");
const least = kept32(-2147483648); if (!($kava_is_i32(least))) $kava_fail("kava: type least: i32 failed (integer-kinds.kava, line 24)");
console.log($kava_i32(small * small, "`*`", "integer-kinds.kava, line 25, column 19"), $kava_rem_i32(least , kept32(-1), "`%`", "integer-kinds.kava, line 25, column 34"), $kava_i32(least + kept32(2147483647), "`+`", "integer-kinds.kava, line 25, column 54"));

// A typed `let` a closure captures stays a value in its cell.
function captured() {
  let count = kept(5); if (!($kava_is_i64(count))) $kava_fail("kava: type count: i64 failed (integer-kinds.kava, line 29)");
  const bump = () => {
    count = $kava_i64(count + 1, "`+`", "integer-kinds.kava, line 31, column 19");
  };
  bump();
  count = $kava_i64(count * 2, "`*`", "integer-kinds.kava, line 34, column 17");
  { const result = count; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-kinds.kava, line 28)"); return result; }
}
console.log(captured());

// A typed `let` in a scope that holds a closure, which none captures: a
// box of the frame, stepped and written as an integer.
function boxed() {
  let n = kept(2); if (!($kava_is_i64(n))) $kava_fail("kava: type n: i64 failed (integer-kinds.kava, line 42)");
  (n = $kava_i64(n + 1, "`++`", "integer-kinds.kava, line 43, column 4"), n - 1);
  n = $kava_i64(n * 3, "`*`", "integer-kinds.kava, line 44, column 9");
  const f = () => {  const result = (1); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-kinds.kava, line 45)"); return result; };
  { const result = $kava_i64(n + f(), "`+`", "integer-kinds.kava, line 46, column 12"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-kinds.kava, line 41)"); return result; }
}
console.log(boxed());

// A `for ... of` over an i64[], its item typed: the walk's hidden places
// stay as they are.
const items = [kept(1), kept(2), kept(40)]; if (!((Array.isArray(items) && items.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type items: i64[] failed (integer-kinds.kava, line 52)");
let total = 0; if (!($kava_is_i64(total))) $kava_fail("kava: type total: i64 failed (integer-kinds.kava, line 53)");
for (const item of items) {
  total = $kava_i64($kava_i64(total + item, "`+`", "integer-kinds.kava, line 55, column 17") - one, "`-`", "integer-kinds.kava, line 55, column 24");
}
console.log(total);

// A typed counter in a loop js-x86 places twice (Versioning), its fast copy's
// slots twins of the integer slots; x86/kava.shale runs this program in
// `guardsflip` mode too, where every side exit runs.
function scaled(values, by) {
  let sum = 0; if (!($kava_is_i64(sum))) $kava_fail("kava: type sum: i64 failed (integer-kinds.kava, line 63)");
  let steps = 0; if (!($kava_is_i64(steps))) $kava_fail("kava: type steps: i64 failed (integer-kinds.kava, line 64)");
  for (let i = 0; i < values.length; (i = $kava_i64(i + 1, "`++`", "integer-kinds.kava, line 65, column 44"), i - 1)) {
    sum = $kava_i64(sum + $kava_i64($kava_item(values, (i), "`[]`", "integer-kinds.kava, line 66, column 23") * by, "`*`", "integer-kinds.kava, line 66, column 27"), "`+`", "integer-kinds.kava, line 66, column 15");
    (steps = $kava_i64(steps + 1, "`++`", "integer-kinds.kava, line 67, column 10"), steps - 1);
  }
  { const result = $kava_i64(sum + steps, "`+`", "integer-kinds.kava, line 69, column 14"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-kinds.kava, line 62)"); return result; }
}
console.log(scaled([kept(1), kept(2), kept(3), kept(4), kept(5), kept(6), kept(7), kept(8), kept(9), kept(10)], kept(1000)));

// Integer parameters (x86/INTEGERS.md, §4): an ordinary function's take
// Integers from every call, a literal's and a double's alike; an arrow's
// stay as they are; and a parameter the function writes keeps its type.
const twice = (x) => { if (!($kava_is_i64(x))) $kava_fail("kava: type x: i64 failed (integer-kinds.kava, line 76)");
  { const result = $kava_i64(x * 2, "`*`", "integer-kinds.kava, line 77, column 12"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-kinds.kava, line 76)"); return result; }
};
function countdown(n, by) {
  let steps = 0; if (!($kava_is_i64(steps))) $kava_fail("kava: type steps: i64 failed (integer-kinds.kava, line 80)");
  while (n > 0) {
    n = $kava_i64(n - by, "`-`", "integer-kinds.kava, line 82, column 11");
    (steps = $kava_i64(steps + 1, "`++`", "integer-kinds.kava, line 83, column 10"), steps - 1);
  }
  { const result = $kava_i64($kava_i64(steps * 100, "`*`", "integer-kinds.kava, line 85, column 16") + n, "`+`", "integer-kinds.kava, line 85, column 22"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-kinds.kava, line 79)"); return result; }
}
console.log(twice($kava_i64(half - one, "`-`", "integer-kinds.kava, line 87, column 24")), countdown(10, 3), countdown(top, kept(3002399751580331)));

// A constructor's and a method's i64 parameters take no Integer from their
// calls (only an ordinary function's do); a typed `let` in the method is
// an integer slot all the same.
class Scale {
  constructor(by) { if (!($kava_is_i64(by))) $kava_fail("kava: type by: i64 failed (integer-kinds.kava, line 93)");
    console.log($kava_i64(by * $kava_edge_kept(kept)(2), "`*`", "integer-kinds.kava, line 94, column 20"));
  }
  times(x) { if (!($kava_is_i64(x))) $kava_fail("kava: type x: i64 failed (integer-kinds.kava, line 96)");
    let y = $kava_i64(x * kept(3), "`*`", "integer-kinds.kava, line 97, column 20"); if (!($kava_is_i64(y))) $kava_fail("kava: type y: i64 failed (integer-kinds.kava, line 97)");
    (y = $kava_i64(y + 1, "`++`", "integer-kinds.kava, line 98, column 6"), y - 1);
    { const result = y; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-kinds.kava, line 96)"); return result; }
  }
}
const scale = new Scale(kept(5));
console.log(scale.times(kept(7)), scale.times(1000), scale.times(kept(3002399751580330)));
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
function $kava_edge_kept(f) {
  return (...$kava_a) => { if (!($kava_is_i64($kava_a[0]))) $kava_fail("kava: type x: i64 failed (integer-kinds.kava, line 6)"); return f(...$kava_a); };
}
