// A scalar replaced object's fields written after its literal: `=`, `+=`,
// `++` and `--` either way round, a boolean set on one branch, across a
// loop's trips; a fresh object each trip of another loop; and two literals
// that read each other's fields as they are made.
function walk(n) {
  const s = { x: 0, y: 1, done: false }; if (!(($kava_is_record(s, ["x", "y", "done"]) && $kava_is_i32(s.x) && $kava_is_i32(s.y) && typeof s.done === "boolean"))) $kava_fail("kava: type s: { x: i32, y: i32, done: boolean } failed (object-scalar-written.kava, line 6)");
  for (let i = 0; i < n; (i = $kava_i32(i + 1, "`++`", "object-scalar-written.kava, line 7, column 32"), i - 1)) {
    s.x = $kava_i32(s.x + i, "`+`", "object-scalar-written.kava, line 8, column 15");
    s.y = $kava_i32(s.y + ( s.x), "`+=`", "object-scalar-written.kava, line 9, column 9");
    let was = (s.x = $kava_i32(s.x + 1, "`++`", "object-scalar-written.kava, line 10, column 23"), s.x - 1); if (!($kava_is_i32(was))) $kava_fail("kava: type was: i32 failed (object-scalar-written.kava, line 10)");
    (s.y = $kava_i32(s.y + 1, "`++`", "object-scalar-written.kava, line 11, column 5"));
    s.y = $kava_i32(s.y - (was = $kava_i32(was - 1, "`--`", "object-scalar-written.kava, line 12, column 20"), was + 1), "`-`", "object-scalar-written.kava, line 12, column 15");
    if (s.y > 1000) s.done = true;
  }
  console.log(s.x, s.y, s.done);
  { const result = s.x; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (object-scalar-written.kava, line 5)"); return result; }
}

let t = 0; if (!($kava_is_i32(t))) $kava_fail("kava: type t: i32 failed (object-scalar-written.kava, line 19)");
for (let k = 0; k < 5; (k = $kava_i32(k + 1, "`++`", "object-scalar-written.kava, line 20, column 30"), k - 1)) {
  const c = { n: k, twice: 0 }; if (!(($kava_is_record(c, ["n", "twice"]) && $kava_is_i32(c.n) && $kava_is_i32(c.twice)))) $kava_fail("kava: type c: { n: i32, twice: i32 } failed (object-scalar-written.kava, line 21)");
  c.twice = $kava_i32(c.n * 2, "`*`", "object-scalar-written.kava, line 22, column 17");
  const d = { a: c.twice, b: c.n }; if (!(($kava_is_record(d, ["a", "b"]) && $kava_is_i32(d.a) && $kava_is_i32(d.b)))) $kava_fail("kava: type d: { a: i32, b: i32 } failed (object-scalar-written.kava, line 23)");
  const e = { a: d.b, b: d.a }; if (!(($kava_is_record(e, ["a", "b"]) && $kava_is_i32(e.a) && $kava_is_i32(e.b)))) $kava_fail("kava: type e: { a: i32, b: i32 } failed (object-scalar-written.kava, line 24)");
  t = $kava_i32($kava_i32($kava_i32($kava_i32(t + c.twice, "`+`", "object-scalar-written.kava, line 25, column 9") + walk($kava_i32(k * 10, "`*`", "object-scalar-written.kava, line 25, column 28")), "`+`", "object-scalar-written.kava, line 25, column 19") + e.a, "`+`", "object-scalar-written.kava, line 25, column 34") - e.b, "`-`", "object-scalar-written.kava, line 25, column 40");
}
console.log(t);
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
