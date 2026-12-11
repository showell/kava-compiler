// Parameters js-x86's facts settle at an Integer, which wasm passes as raw
// i64s (wasm/roc/LowerSignatures.roc, `integer_signatures`): a counter passed down, a
// literal argument (an i64 constant at the call), a negative argument (a
// difference: a literal `-5` is a negation, a double, and makes its
// parameter a number), a parameter rounded down by `Math.floor(n / w)`, two
// parameters of which one is an integer and one a fraction, a parameter
// written with a fraction inside its function (an f64 still), and a
// recursion, held to node.
//
// Typed, a parameter that takes a fraction is a number, and an integer
// reaches it by `toNumber`.
function scaled(i, k) {
  { const result = $kava_i32($kava_i32(i * k, "`*`", "integer-parameters.kava, line 13, column 12") + 1, "`+`", "integer-parameters.kava, line 13, column 16"); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (integer-parameters.kava, line 12)"); return result; }
}
function halves(n, x) {
  { const result = n + x; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (integer-parameters.kava, line 15)"); return result; }
}
function rewritten(n) {
  n = n / 4;
  { const result = n; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (integer-parameters.kava, line 18)"); return result; }
}
function down(n) {
  if (n <= 0) { const result = 0; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (integer-parameters.kava, line 22)"); return result; }
  { const result = $kava_i32(n + down($kava_i32(n - 1, "`-`", "integer-parameters.kava, line 24, column 21")), "`+`", "integer-parameters.kava, line 24, column 12"); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (integer-parameters.kava, line 22)"); return result; }
}
function bucket(n, w) {
  { const result = Math.floor((n) / (w)); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (integer-parameters.kava, line 26)"); return result; }
}
function digit(bits, place) {
  { const result = Math.floor((bits) / (place)) % 4; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (integer-parameters.kava, line 29)"); return result; }
}
let total = 0; if (!($kava_is_i32(total))) $kava_fail("kava: type total: i32 failed (integer-parameters.kava, line 32)");
for (let i = 0; i < 13; (i = $kava_i32(i + 1, "`++`", "integer-parameters.kava, line 33, column 31"), i - 1)) total = $kava_i32(total + scaled($kava_i32(i - 6, "`-`", "integer-parameters.kava, line 33, column 60"), 3), "`+`", "integer-parameters.kava, line 33, column 49");
console.log(total, scaled(-5, 2), scaled(0, 0));
let buckets = 0; if (!(typeof buckets === "number")) $kava_fail("kava: type buckets: number failed (integer-parameters.kava, line 35)");
for (let i = 0; i < 21; (i = $kava_i32(i + 1, "`++`", "integer-parameters.kava, line 36, column 31"), i - 1)) buckets = buckets + bucket($kava_i32(i - 10, "`-`", "integer-parameters.kava, line 36, column 64"), 4) * 100 + bucket(i, 3);
console.log(buckets);
let mixed = 0; if (!(typeof mixed === "number")) $kava_fail("kava: type mixed: number failed (integer-parameters.kava, line 38)");
for (let i = 0; i < 5; (i = $kava_i32(i + 1, "`++`", "integer-parameters.kava, line 39, column 30"), i - 1)) mixed = mixed + halves((i), 0.25);
console.log(mixed);
let last = 0; if (!($kava_is_i32(last))) $kava_fail("kava: type last: i32 failed (integer-parameters.kava, line 41)");
for (let i = 0; i < 10; (i = $kava_i32(i + 1, "`++`", "integer-parameters.kava, line 42, column 31"), i - 1)) last = i;
console.log(scaled(last, 7), rewritten((last)), rewritten(3));
console.log(down(10), down(0), down(-3));
let digits = 0; if (!(typeof digits === "number")) $kava_fail("kava: type digits: number failed (integer-parameters.kava, line 45)");
for (let bits = 0; bits < 1000; (bits = $kava_i32(bits + 1, "`++`", "integer-parameters.kava, line 46, column 42"), bits - 1)) digits = digits + digit(bits, 16) + digit(bits, 1);
console.log(digits);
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
