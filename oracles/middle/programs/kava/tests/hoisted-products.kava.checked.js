// Products a loop makes once, before its head (x86/roc/LoopInvariants.roc,
// `products`), each pass making a new array the collector may take; and
// the shapes that keep their product in the loop or its test in place.
// `kept`'s `a * b + j` is made before the loop, its range tested on the
// read's cold way; with no pass, or a pass that never reaches the `*`, a
// product past 2^53 traps nowhere, as in checked mode.
function kept(cells, x, y, n) {
  const a = $kava_rem_i64(x , 1073741824, "`%`", "hoisted-products.kava, line 8, column 20"); if (!($kava_is_i64(a))) $kava_fail("kava: type a: i64 failed (hoisted-products.kava, line 8)");
  const b = $kava_rem_i64(y , 1073741824, "`%`", "hoisted-products.kava, line 9, column 20"); if (!($kava_is_i64(b))) $kava_fail("kava: type b: i64 failed (hoisted-products.kava, line 9)");
  let count = 0; if (!($kava_is_i64(count))) $kava_fail("kava: type count: i64 failed (hoisted-products.kava, line 10)");
  for (let j = 0; j < n; (j = $kava_i64(j + 1, "`++`", "hoisted-products.kava, line 11, column 32"), j - 1)) {
    const pair = [j, $kava_i64(j + 1, "`+`", "hoisted-products.kava, line 12, column 31")]; if (!((Array.isArray(pair) && pair.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type pair: i64[] failed (hoisted-products.kava, line 12)");
    if ($kava_item(cells, ($kava_i64($kava_i64(a * b, "`*`", "hoisted-products.kava, line 13, column 17") + j, "`+`", "hoisted-products.kava, line 13, column 21")), "`[]`", "hoisted-products.kava, line 13, column 14") && $kava_item(pair, (1), "`[]`", "hoisted-products.kava, line 13, column 33") > $kava_item(pair, (0), "`[]`", "hoisted-products.kava, line 13, column 43")) (count = $kava_i64(count + 1, "`++`", "hoisted-products.kava, line 13, column 53"), count - 1);
  }
  { const result = count; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (hoisted-products.kava, line 7)"); return result; }
}
function skipped(cells, x, y, n) {
  const a = $kava_rem_i64(x , 1073741824, "`%`", "hoisted-products.kava, line 18, column 20"); if (!($kava_is_i64(a))) $kava_fail("kava: type a: i64 failed (hoisted-products.kava, line 18)");
  const b = $kava_rem_i64(y , 1073741824, "`%`", "hoisted-products.kava, line 19, column 20"); if (!($kava_is_i64(b))) $kava_fail("kava: type b: i64 failed (hoisted-products.kava, line 19)");
  let count = 0; if (!($kava_is_i64(count))) $kava_fail("kava: type count: i64 failed (hoisted-products.kava, line 20)");
  for (let j = 0; j < n; (j = $kava_i64(j + 1, "`++`", "hoisted-products.kava, line 21, column 32"), j - 1)) {
    if (j < 0 && $kava_item(cells, ($kava_i64($kava_i64(a * b, "`*`", "hoisted-products.kava, line 22, column 26") + j, "`+`", "hoisted-products.kava, line 22, column 30")), "`[]`", "hoisted-products.kava, line 22, column 23")) (count = $kava_i64(count + 1, "`++`", "hoisted-products.kava, line 22, column 41"), count - 1);
  }
  { const result = count; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (hoisted-products.kava, line 17)"); return result; }
}
// The product alone, not an index: its test stays at the `*`.
function alone(x, y, n) {
  const a = $kava_rem_i64(x , 1073741824, "`%`", "hoisted-products.kava, line 28, column 20"); if (!($kava_is_i64(a))) $kava_fail("kava: type a: i64 failed (hoisted-products.kava, line 28)");
  const b = $kava_rem_i64(y , 1073741824, "`%`", "hoisted-products.kava, line 29, column 20"); if (!($kava_is_i64(b))) $kava_fail("kava: type b: i64 failed (hoisted-products.kava, line 29)");
  let total = 0; if (!($kava_is_i64(total))) $kava_fail("kava: type total: i64 failed (hoisted-products.kava, line 30)");
  for (let j = 0; j < n; (j = $kava_i64(j + 1, "`++`", "hoisted-products.kava, line 31, column 32"), j - 1)) {
    total = $kava_i64(total + $kava_i64(a * b, "`*`", "hoisted-products.kava, line 32, column 23"), "`+`", "hoisted-products.kava, line 32, column 19");
  }
  { const result = total; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (hoisted-products.kava, line 27)"); return result; }
}
// A factor the loop writes: the product is made at each pass.
function written(cells, x, y, n) {
  let a = $kava_rem_i64(x , 1073741824, "`%`", "hoisted-products.kava, line 38, column 18"); if (!($kava_is_i64(a))) $kava_fail("kava: type a: i64 failed (hoisted-products.kava, line 38)");
  const b = $kava_rem_i64(y , 1073741824, "`%`", "hoisted-products.kava, line 39, column 20"); if (!($kava_is_i64(b))) $kava_fail("kava: type b: i64 failed (hoisted-products.kava, line 39)");
  let count = 0; if (!($kava_is_i64(count))) $kava_fail("kava: type count: i64 failed (hoisted-products.kava, line 40)");
  for (let j = 0; j < n; (j = $kava_i64(j + 1, "`++`", "hoisted-products.kava, line 41, column 32"), j - 1)) {
    if ($kava_item(cells, ($kava_i64($kava_i64(a * b, "`*`", "hoisted-products.kava, line 42, column 17") + j, "`+`", "hoisted-products.kava, line 42, column 21")), "`[]`", "hoisted-products.kava, line 42, column 14")) (count = $kava_i64(count + 1, "`++`", "hoisted-products.kava, line 42, column 32"), count - 1);
    a = $kava_rem_i64(a , 2, "`%`", "hoisted-products.kava, line 43, column 11");
  }
  { const result = count; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (hoisted-products.kava, line 37)"); return result; }
}
const cells = [true, false, true, true, false, true, true]; if (!((Array.isArray(cells) && cells.every(($kava_item_1) => typeof $kava_item_1 === "boolean")))) $kava_fail("kava: type cells: boolean[] failed (hoisted-products.kava, line 47)");
console.log(kept(cells, 2, 2, 3));
console.log(kept(cells, 1000000000, 10000000, 0));
console.log(skipped(cells, 1000000000, 10000000, 5));
console.log(alone(3, 4, 5));
console.log(written(cells, 3, 1, 4));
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
