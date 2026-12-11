// Contracts kava proves (LANGUAGE.md, "Contracts"): a `requires` proved at
// every call, an `ensures` at every `return`, over integer intervals and the
// differences of pairs of variables. Strip and checked modes print the same,
// and neither writes a check of them: the proof is the enforcement.
function clamp(x, lo, hi) {
  if (x < lo) { const result = lo; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (contracts.kava, line 5)"); return result; }
  if (x > hi) { const result = hi; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (contracts.kava, line 5)"); return result; }
  { const result = x; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (contracts.kava, line 5)"); return result; }
}

// A span of a row, `0 <= from <= to <= width`, as the rasterizer's fill
// will take it.
function fill(from, to, width)


{
  let count = 0; if (!($kava_is_i32(count))) $kava_fail("kava: type count: i32 failed (contracts.kava, line 17)");
  for (let x = from; x < to; (x = $kava_i32(x + 1, "`++`", "contracts.kava, line 18, column 36"), x - 1)) (count = $kava_i32(count + 1, "`++`", "contracts.kava, line 18, column 45"), count - 1);
  { const result = count; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (contracts.kava, line 13)"); return result; }
}

// Each end clipped to the row: the `if`s prove the span's order and bounds.
function span(a, b, width) {
  let from = a; if (!($kava_is_i32(from))) $kava_fail("kava: type from: i32 failed (contracts.kava, line 24)");
  if (from < 0) from = 0;
  let to = b; if (!($kava_is_i32(to))) $kava_fail("kava: type to: i32 failed (contracts.kava, line 26)");
  if (to > width) to = width;
  if (from <= to) { const result = fill(from, to, width); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (contracts.kava, line 23)"); return result; }
  { const result = 0; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (contracts.kava, line 23)"); return result; }
}

// `from = to - 1` relates the two: an interval alone can't prove the order.
function before(to, width) {
  let from = $kava_i32(to - 1, "`-`", "contracts.kava, line 34, column 22"); if (!($kava_is_i32(from))) $kava_fail("kava: type from: i32 failed (contracts.kava, line 34)");
  if (from < 0) from = 0;
  { const result = fill(from, to, width); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (contracts.kava, line 33)"); return result; }
}

// `Math.min` and `Math.max` relate their value to each argument.
function clipped(a, b, width) {
  const from = Math.max(0, Math.min(a, b)); if (!($kava_is_i32(from))) $kava_fail("kava: type from: i32 failed (contracts.kava, line 41)");
  const to = Math.min(width, Math.max(a, b)); if (!($kava_is_i32(to))) $kava_fail("kava: type to: i32 failed (contracts.kava, line 42)");
  if (from <= to) { const result = fill(from, to, width); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (contracts.kava, line 40)"); return result; }
  { const result = 0; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (contracts.kava, line 40)"); return result; }
}

function next(n) {
  { const result = $kava_i32(n + 1, "`+`", "contracts.kava, line 48, column 12"); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (contracts.kava, line 47)"); return result; }
}

// A loop's counter keeps its lower bound, and its test its upper one.
function total(n) {
  let sum = 0; if (!($kava_is_i32(sum))) $kava_fail("kava: type sum: i32 failed (contracts.kava, line 53)");
  for (let i = 0; i < n; (i = $kava_i32(i + 1, "`++`", "contracts.kava, line 54, column 32"), i - 1)) sum = $kava_i32(sum + ( next(i)), "`+=`", "contracts.kava, line 54, column 40");
  { const result = sum; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (contracts.kava, line 52)"); return result; }
}

// A value the loop only moves toward zero (`divTrunc` or `%` by a literal
// at least 1) keeps the 0 it starts at or above.
function digit16(d) {
  { const result = d; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (contracts.kava, line 60)"); return result; }
}
function digit_sum(n) {
  let v = n; if (!($kava_is_i32(v))) $kava_fail("kava: type v: i32 failed (contracts.kava, line 64)");
  let sum = 0; if (!($kava_is_i32(sum))) $kava_fail("kava: type sum: i32 failed (contracts.kava, line 65)");
  while (v > 0) {
    sum = $kava_i32(sum + ( digit16($kava_rem_i32(v , 16, "`%`", "contracts.kava, line 67, column 22"))), "`+=`", "contracts.kava, line 67, column 9");
    v = $kava_div_i32(v, 16, "`divTrunc`", "contracts.kava, line 68, column 9");
  }
  { const result = sum; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (contracts.kava, line 63)"); return result; }
}

console.log(clamp(5, 0, 3), clamp(-2, 0, 3), span(2, 7, 10), span(8, 3, 10));
console.log(before(4, 10), next(41), total(10), fill(0, 3, 3));
console.log(clipped(7, 2, 10), clipped(-4, 30, 10), clipped(20, 30, 10));
console.log(digit_sum(255), digit_sum(0));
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
