// An integer on the stack under a conversion's call stays an integer: the
// conversion's name (`divTrunc`, `divFloor`, `toI32`) takes no value, so the
// value under it isn't made a double (wasm/roc/LowerInstructions.roc,
// `operand_count`). Nibble's `step(run, divTrunc(program, place) % 4)`,
// inlined, has `run` there. Beside them, a fraction under a conversion,
// which stays a double, and `process` under an integer's sum.
function step(run, op) {
  if (op === 1 && run === 0) { const result = 4; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-under-conversion.kava, line 7)"); return result; }
  if (op === 2) { const result = $kava_i64(run - 1, "`-`", "integer-under-conversion.kava, line 9, column 28"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-under-conversion.kava, line 7)"); return result; }
  { const result = $kava_i64(run + op, "`+`", "integer-under-conversion.kava, line 10, column 14"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-under-conversion.kava, line 7)"); return result; }
}
function walked(n, places) {
  let run = n; if (!($kava_is_i64(run))) $kava_fail("kava: type run: i64 failed (integer-under-conversion.kava, line 13)");
  for (const place of places) run = step(run, $kava_rem_i64($kava_div_i64(n, place, "`divTrunc`", "integer-under-conversion.kava, line 14, column 47") , 4, "`%`", "integer-under-conversion.kava, line 14, column 66"));
  { const result = run; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-under-conversion.kava, line 12)"); return result; }
}
function summed(a, b, c) {
  { const result = $kava_i64($kava_i64($kava_i64(a + $kava_div_i64(b, c, "`divTrunc`", "integer-under-conversion.kava, line 18, column 14"), "`+`", "integer-under-conversion.kava, line 18, column 12") - $kava_i64($kava_floor_div_i64(b, c, "`divFloor`", "integer-under-conversion.kava, line 18, column 31") * 2, "`*`", "integer-under-conversion.kava, line 18, column 46"), "`-`", "integer-under-conversion.kava, line 18, column 29") + ($kava_to_i32(a, "integer-under-conversion.kava, line 18, column 58")), "`+`", "integer-under-conversion.kava, line 18, column 50"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (integer-under-conversion.kava, line 17)"); return result; }
}
function edges(big) {
  { const result = [$kava_i64(big - $kava_div_i64(big, 2, "`divTrunc`", "integer-under-conversion.kava, line 21, column 17"), "`-`", "integer-under-conversion.kava, line 21, column 15"), $kava_i64($kava_i64(-big, "`-`", "integer-under-conversion.kava, line 21, column 35") + $kava_floor_div_i64(big, 3, "`divFloor`", "integer-under-conversion.kava, line 21, column 42"), "`+`", "integer-under-conversion.kava, line 21, column 40"), $kava_i64(big - $kava_div_i64($kava_i64(-big, "`-`", "integer-under-conversion.kava, line 21, column 75"), -1, "`divTrunc`", "integer-under-conversion.kava, line 21, column 66"), "`-`", "integer-under-conversion.kava, line 21, column 64")]; if (!((Array.isArray(result) && result.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type result: i64[] failed (integer-under-conversion.kava, line 20)"); return result; }
}
function fractions(d, n) {
  { const result = d + ($kava_div_i64(n, 3, "`divTrunc`", "integer-under-conversion.kava, line 24, column 23")); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (integer-under-conversion.kava, line 23)"); return result; }
}
console.log(walked(2023, [1024, 256, 64, 16, 4, 1]), walked(5, [4, 1]), walked(0, [1]));
console.log(summed(10, 17, 4), summed(-10, -17, 4), summed(7, 9007199254740991, 9007199254740991));
const e = edges(9007199254740991); if (!((Array.isArray(e) && e.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type e: i64[] failed (integer-under-conversion.kava, line 28)");
const o = edges(1); if (!((Array.isArray(o) && o.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type o: i64[] failed (integer-under-conversion.kava, line 29)");
console.log($kava_item(e, (0), "`[]`", "integer-under-conversion.kava, line 30, column 14"), $kava_item(e, (1), "`[]`", "integer-under-conversion.kava, line 30, column 20"), $kava_item(e, (2), "`[]`", "integer-under-conversion.kava, line 30, column 26"), $kava_item(o, (0), "`[]`", "integer-under-conversion.kava, line 30, column 32"), $kava_item(o, (1), "`[]`", "integer-under-conversion.kava, line 30, column 38"), $kava_item(o, (2), "`[]`", "integer-under-conversion.kava, line 30, column 44"));
console.log(fractions(0.25, 10), fractions(-1.5, -10));
const seven = 7; if (!($kava_is_i64(seven))) $kava_fail("kava: type seven: i64 failed (integer-under-conversion.kava, line 32)");
console.log(process.argv.length > 99 ? 1 : $kava_i64(3 + $kava_div_i64(seven, 2, "`divTrunc`", "integer-under-conversion.kava, line 33, column 48"), "`+`", "integer-under-conversion.kava, line 33, column 46"));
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
