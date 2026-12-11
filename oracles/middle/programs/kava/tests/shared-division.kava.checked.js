// `divTrunc` and `%` of the same two slots, one after the other, share
// one `idiv` (x86/roc/TypedLowering.roc, `shared_remainder`): every sign
// pair, i64's edge, a dividend smaller than its divisor, and two near
// misses that divide twice, a slot written between and the slots crossed.
function split(a, b) {
  const q = $kava_div_i64(a, b, "`divTrunc`", "shared-division.kava, line 6, column 18"); if (!($kava_is_i64(q))) $kava_fail("kava: type q: i64 failed (shared-division.kava, line 6)");
  const r = $kava_rem_i64(a , b, "`%`", "shared-division.kava, line 7, column 20"); if (!($kava_is_i64(r))) $kava_fail("kava: type r: i64 failed (shared-division.kava, line 7)");
  { const result = q + " " + r; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (shared-division.kava, line 5)"); return result; }
}
function rewritten(a, b) {
  let x = a; if (!($kava_is_i64(x))) $kava_fail("kava: type x: i64 failed (shared-division.kava, line 11)");
  const q = $kava_div_i64(x, b, "`divTrunc`", "shared-division.kava, line 12, column 18"); if (!($kava_is_i64(q))) $kava_fail("kava: type q: i64 failed (shared-division.kava, line 12)");
  x = $kava_i64(x + 1, "`+`", "shared-division.kava, line 13, column 9");
  const r = $kava_rem_i64(x , b, "`%`", "shared-division.kava, line 14, column 20"); if (!($kava_is_i64(r))) $kava_fail("kava: type r: i64 failed (shared-division.kava, line 14)");
  { const result = q + " " + r; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (shared-division.kava, line 10)"); return result; }
}
function crossed(a, b) {
  const q = $kava_div_i64(a, b, "`divTrunc`", "shared-division.kava, line 18, column 18"); if (!($kava_is_i64(q))) $kava_fail("kava: type q: i64 failed (shared-division.kava, line 18)");
  const r = $kava_rem_i64(b , a, "`%`", "shared-division.kava, line 19, column 20"); if (!($kava_is_i64(r))) $kava_fail("kava: type r: i64 failed (shared-division.kava, line 19)");
  { const result = q + " " + r; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (shared-division.kava, line 17)"); return result; }
}

console.log(split(17, 5), split(-17, 5), split(17, -5), split(-17, -5));
console.log(split(9007199254740991, 10), split(-9007199254740991, 7), split(5, 9));
console.log(rewritten(17, 5), crossed(3, 17));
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
