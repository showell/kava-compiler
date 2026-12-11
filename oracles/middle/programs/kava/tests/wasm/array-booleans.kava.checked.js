// Arrays of booleans: a sieve of flags written in place, a literal, pushed
// to, read in tests and walked, printed one by one.
function sieve(n) {
  const prime = []; if (!((Array.isArray(prime) && prime.every(($kava_item_1) => typeof $kava_item_1 === "boolean")))) $kava_fail("kava: type prime: boolean[] failed (array-booleans.kava, line 4)");
  for (let i = 0; i < n; (i = $kava_i32(i + 1, "`++`", "array-booleans.kava, line 5, column 32"), i - 1)) prime.push(i > 1);
  for (let i = 2; $kava_i32(i * i, "`*`", "array-booleans.kava, line 6, column 26") < n; (i = $kava_i32(i + 1, "`++`", "array-booleans.kava, line 6, column 36"), i - 1)) {
    if ($kava_item(prime, (i), "`[]`", "array-booleans.kava, line 7, column 14")) {
      for (let j = $kava_i32(i * i, "`*`", "array-booleans.kava, line 8, column 27"); j < n; j = $kava_i32(j + i, "`+`", "array-booleans.kava, line 8, column 45")) $kava_slot(prime, (j), "`[]`", "array-booleans.kava, line 8, column 55").item = false;
    }
  }
  { const result = prime; if (!((Array.isArray(result) && result.every(($kava_item_1) => typeof $kava_item_1 === "boolean")))) $kava_fail("kava: type result: boolean[] failed (array-booleans.kava, line 3)"); return result; }
}

const prime = sieve(60); if (!((Array.isArray(prime) && prime.every(($kava_item_1) => typeof $kava_item_1 === "boolean")))) $kava_fail("kava: type prime: boolean[] failed (array-booleans.kava, line 14)");
let count = 0; if (!($kava_is_i32(count))) $kava_fail("kava: type count: i32 failed (array-booleans.kava, line 15)");
let list = ""; if (!(typeof list === "string")) $kava_fail("kava: type list: string failed (array-booleans.kava, line 16)");
for (let i = 0; i < prime.length; (i = $kava_i64(i + 1, "`++`", "array-booleans.kava, line 17, column 41"), i - 1)) {
  if ($kava_item(prime, (i), "`[]`", "array-booleans.kava, line 18, column 12")) {
    (count = $kava_i32(count + 1, "`++`", "array-booleans.kava, line 19, column 10"), count - 1);
    list = list + i + " ";
  }
}
console.log(count, list);
const flags = [true, false, true]; if (!((Array.isArray(flags) && flags.every(($kava_item_1) => typeof $kava_item_1 === "boolean")))) $kava_fail("kava: type flags: boolean[] failed (array-booleans.kava, line 24)");
flags.push(!$kava_item(flags, (1), "`[]`", "array-booleans.kava, line 25, column 18"));
$kava_slot(flags, (0), "`[]`", "array-booleans.kava, line 26, column 6").item = $kava_item(flags, (0), "`[]`", "array-booleans.kava, line 26, column 17") === true && $kava_item(flags, (1), "`[]`", "array-booleans.kava, line 26, column 38") === true;
for (const f of flags) console.log(f);
console.log($kava_item(flags, (3), "`[]`", "array-booleans.kava, line 28, column 18") === true, flags.length);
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
