// Integer arithmetic that wasm does in i64 with its checks in i64
// (wasm/roc/LowerOperators.roc): i64 products whose range kava traps, by `i64.mul`
// when both operands are at most 2^26 in size and by doubles past it
// (`checked_product_instructions`), at 2^26, 2^31 and 2^53's edges, and
// one with a local pushed over it before its `+`; `divTrunc` and
// `divFloor` of two integers by `i64.div_s`
// (`integer_division_instructions`), by 1 and -1, and near 2^53; `%` of two
// integers by `i64.rem_s` (`integer_remainder_instructions`); loops whose
// counter's step has no range trap, up to 2^53 - 1 (`bounded_steps`); and
// each operation whose JavaScript answer is -0, which kava's integers hold
// as 0 (kava/LANGUAGE.md, "No -0"): `*`, `%`, the divisions, unary `-`,
// `*=`, `%=`, `toI32` and `toI64`.
// node prints -0 for those; the port is held to its checked build
// (kava/tests/wasm/integer-checked.checked.out), which prints 0.
function wide(s, d, k) {
  { const result = $kava_i64(s + $kava_i64(d * k, "`*`", "integer-checked.kava, line 16, column 16"), "`+`", "integer-checked.kava, line 16, column 12"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-checked.kava, line 15)"); return result; }
}
function lin(r, w, c) {
  { const result = $kava_i64($kava_i64(r * w, "`*`", "integer-checked.kava, line 19, column 12") + c, "`+`", "integer-checked.kava, line 19, column 16"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-checked.kava, line 18)"); return result; }
}
function trunc(a, b) {
  { const result = $kava_div_i64(a, b, "`divTrunc`", "integer-checked.kava, line 22, column 10"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-checked.kava, line 21)"); return result; }
}
function floor(a, b) {
  { const result = $kava_floor_div_i64(a, b, "`divFloor`", "integer-checked.kava, line 25, column 10"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-checked.kava, line 24)"); return result; }
}
function rem(a, b) {
  { const result = $kava_rem_i64(a , b, "`%`", "integer-checked.kava, line 28, column 12"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-checked.kava, line 27)"); return result; }
}
const edges = [0, 1, -1, 2, -2, 67108863, -67108863, 67108864, -67108864, 67108865, -67108865, 94906265, -94906265]; if (!((Array.isArray(edges) && edges.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type edges: i64[] failed (integer-checked.kava, line 30)");
let sum = 0; if (!($kava_is_i64(sum))) $kava_fail("kava: type sum: i64 failed (integer-checked.kava, line 31)");
for (const d of edges) {
  for (const k of edges) sum = $kava_rem_i64(($kava_i64($kava_i64(sum * 31, "`*`", "integer-checked.kava, line 33, column 37") + $kava_rem_i64(wide(0, d, k) , 1000000007, "`%`", "integer-checked.kava, line 33, column 58"), "`+`", "integer-checked.kava, line 33, column 42")) , 1000000007, "`%`", "integer-checked.kava, line 33, column 72");
}
console.log(sum);
console.log(wide(0, 67108864, 67108864), wide(0, -67108864, 67108864), wide(1, 67108863, 67108863));
console.log(wide(0, 2147483648, 4194303), wide(-1, -2147483648, 4194303), wide(0, 4194303, -2147483648));
console.log(wide(0, 9007199254740991, 1), wide(0, -9007199254740991, 1), wide(0, 9007199254740991, -1), wide(0, 1, -9007199254740991));
console.log(wide(0, 94906265, 94906265), wide(-9007199254740991, 94906265, 94906265), wide(5, 0, -9007199254740991), wide(-5, -9007199254740991, 0));
const pairs = [7, 2, -7, 2, 7, -2, -7, -2, 0, -5, 0, 5, -1, 5, 1, -5, 6, -3, -6, 3, 9007199254740991, 2, -9007199254740991, 3, 9007199254740991, -1, -9007199254740991, -1, 9007199254740991, 9007199254740990, 9007199254740990, 9007199254740991, -9007199254740990, 9007199254740991, 2147483647, -1, -2147483648, -1]; if (!((Array.isArray(pairs) && pairs.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type pairs: i64[] failed (integer-checked.kava, line 40)");
for (let i = 0; $kava_i64(i + 1, "`+`", "integer-checked.kava, line 41, column 24") < pairs.length; i = $kava_i64(i + ( 2), "`+=`", "integer-checked.kava, line 41, column 46")) {
  const a = $kava_item(pairs, (i), "`[]`", "integer-checked.kava, line 42, column 23"); if (!($kava_is_i64(a))) $kava_fail("kava: type a: i64 failed (integer-checked.kava, line 42)");
  const b = $kava_item(pairs, ($kava_i64(i + 1, "`+`", "integer-checked.kava, line 43, column 26")), "`[]`", "integer-checked.kava, line 43, column 23"); if (!($kava_is_i64(b))) $kava_fail("kava: type b: i64 failed (integer-checked.kava, line 43)");
  console.log(a, b, trunc(a, b), floor(a, b), rem(a, b));
}
console.log(lin(-5, 0, 0), lin(0, -5, 0), lin(199, 200, 199), lin(-94906265, 94906265, 5), lin(2147483648, 4194303, -1));
let near = 0; if (!($kava_is_i64(near))) $kava_fail("kava: type near: i64 failed (integer-checked.kava, line 47)");
for (let i = 9007199254740985; i < 9007199254740991; (i = $kava_i64(i + 1, "`++`", "integer-checked.kava, line 48, column 60"), i - 1)) near = $kava_i64(near + ($kava_i64(i - 9007199254740985, "`-`", "integer-checked.kava, line 48, column 81")), "`+`", "integer-checked.kava, line 48, column 76");
const top = 9007199254740991; if (!($kava_is_i64(top))) $kava_fail("kava: type top: i64 failed (integer-checked.kava, line 49)");
for (let i = $kava_i64(top - 3, "`-`", "integer-checked.kava, line 50, column 23"); i < top; (i = $kava_i64(i + 1, "`++`", "integer-checked.kava, line 50, column 38"), i - 1)) near = $kava_i64(near + 1, "`+`", "integer-checked.kava, line 50, column 54");
console.log(near);
let walked = 0; if (!($kava_is_i64(walked))) $kava_fail("kava: type walked: i64 failed (integer-checked.kava, line 52)");
for (let i = -50; i < 50; (i = $kava_i64(i + 1, "`++`", "integer-checked.kava, line 53, column 33"), i - 1)) walked = $kava_i64($kava_i64($kava_i64(walked + $kava_i64($kava_div_i64(i, 7, "`divTrunc`", "integer-checked.kava, line 53, column 55") * 3, "`*`", "integer-checked.kava, line 53, column 70"), "`+`", "integer-checked.kava, line 53, column 53") + $kava_floor_div_i64(i, 7, "`divFloor`", "integer-checked.kava, line 53, column 76"), "`+`", "integer-checked.kava, line 53, column 74") + $kava_rem_i64(i , 7, "`%`", "integer-checked.kava, line 53, column 95"), "`+`", "integer-checked.kava, line 53, column 91");
console.log(walked);
function negated(a) {
  { const result = $kava_i64(-a, "`-`", "integer-checked.kava, line 56, column 10"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-checked.kava, line 55)"); return result; }
}
function negated32(a) {
  { const result = $kava_i32(-a, "`-`", "integer-checked.kava, line 59, column 10"); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (integer-checked.kava, line 58)"); return result; }
}
const n = -0; if (!(typeof n === "number")) $kava_fail("kava: type n: number failed (integer-checked.kava, line 61)");
let x = 0; if (!($kava_is_i64(x))) $kava_fail("kava: type x: i64 failed (integer-checked.kava, line 62)");
x = $kava_i64(-x, "`-`", "integer-checked.kava, line 63, column 5");
let m = -5; if (!($kava_is_i64(m))) $kava_fail("kava: type m: i64 failed (integer-checked.kava, line 64)");
m = $kava_i64(m * ( 0), "`*=`", "integer-checked.kava, line 65, column 3");
let r = -6; if (!($kava_is_i64(r))) $kava_fail("kava: type r: i64 failed (integer-checked.kava, line 66)");
r = $kava_rem_i64(r, ( 3), "`%=`", "integer-checked.kava, line 67, column 3");
console.log(negated(0), negated32(0), x, m, r, $kava_to_i64(n, "integer-checked.kava, line 68, column 48"), $kava_to_i32(n, "integer-checked.kava, line 68, column 58"), $kava_to_i64(-0, "integer-checked.kava, line 68, column 68"));
console.log(Math.min(0, rem(-6, 3)), Math.max(rem(-4, 2), 0), $kava_div_i64($kava_i64(walked - walked, "`-`", "integer-checked.kava, line 69, column 79"), -3, "`divTrunc`", "integer-checked.kava, line 69, column 63"));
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
