// The bitwise operators of numbers, each operand made ToInt32's: whole
// numbers either side of 0, fractions (truncated toward 0), numbers past
// 2^31, 2^32, 2^53 and 2^63 (taken modulo 2^32), -0, NaN and the
// infinities (0), shift counts past 31 and negative (modulo 32), and `>>>`
// read unsigned.
//
// Typed, the bitwise operators take i32s alone, and kava has no conversion
// that wraps as ToInt32 does (`toI32` traps on a fraction or a value out of
// range), so `wrap` is ToInt32 written out.
function wrap(x) {
  if (x !== x || x === Infinity || x === -Infinity) { const result = 0; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (bitwise.kava, line 10)"); return result; }
  const whole = Math.trunc(x); if (!(typeof whole === "number")) $kava_fail("kava: type whole: number failed (bitwise.kava, line 12)");
  const u = whole - Math.floor(whole / 4294967296) * 4294967296; if (!(typeof u === "number")) $kava_fail("kava: type u: number failed (bitwise.kava, line 13)");
  { const result = $kava_to_i32(u >= 2147483648 ? u - 4294967296 : u, "bitwise.kava, line 14, column 10"); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (bitwise.kava, line 10)"); return result; }
}

function show(x, y) {
  const a = wrap(x); if (!($kava_is_i32(a))) $kava_fail("kava: type a: i32 failed (bitwise.kava, line 18)");
  const b = wrap(y); if (!($kava_is_i32(b))) $kava_fail("kava: type b: i32 failed (bitwise.kava, line 19)");
  console.log(a & b, a | b, a ^ b, a << b, a >> b, a >>> b, ~a, ~b);
}

show(12, 10);
show(-1, 1);
show(-12, 3);
show(3.7, -3.7);
show(2147483647, 1);
show(2147483648, 31);
show(4294967296 + 5, 33);
show(-4294967301, -1);
show(9007199254740993, 2);
show(1e300, 7);
show(-0, 0);
show(0 / 0, 1 / 0);
show(-1 / 0, 32);
show(9223372036854775808, 4);
show(-9223372036854777856, 6);

// In loops: a hash folded with `^` and `>>>`, and bits counted.
function hash(n) {
  let h = 2166136261; if (!(typeof h === "number")) $kava_fail("kava: type h: number failed (bitwise.kava, line 41)");
  let i = 0; if (!($kava_is_i32(i))) $kava_fail("kava: type i: i32 failed (bitwise.kava, line 42)");
  while (i < n) {
    h = (wrap(h) ^ (i & 255));
    h = (wrap(h * 16777619) >>> 0);
    i = $kava_i32(i + 1, "`+`", "bitwise.kava, line 46, column 11");
  }
  { const result = h; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (bitwise.kava, line 40)"); return result; }
}
console.log(hash(10), hash(1000));

function bits(x) {
  let count = 0; if (!($kava_is_i32(count))) $kava_fail("kava: type count: i32 failed (bitwise.kava, line 53)");
  let v = wrap(x); if (!($kava_is_i32(v))) $kava_fail("kava: type v: i32 failed (bitwise.kava, line 54)");
  while (v !== 0) {
    count = $kava_i32(count + (v & 1), "`+`", "bitwise.kava, line 56, column 19");
    v = $kava_to_i32(v >>> 1, "bitwise.kava, line 57, column 9");
  }
  { const result = count; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (bitwise.kava, line 52)"); return result; }
}
console.log(bits(0), bits(255), bits(-1), bits(2863311530));
let flags = 0; if (!($kava_is_i32(flags))) $kava_fail("kava: type flags: i32 failed (bitwise.kava, line 62)");
flags |= 4;
flags |= 1;
flags &= ~4;
flags ^= 8;
flags <<= 2;
flags >>= 1;
console.log(flags, flags >>> 0, ~~wrap(-5.9), 1 << 31, (1 << 31) >>> 0);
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
