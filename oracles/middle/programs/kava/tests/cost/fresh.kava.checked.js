// Fresh values grown at most once a trip of one loop are at most n, so
// walking them keeps the claim: the near misses of the refused
// cost-fresh-*.kava tests, which grow theirs past n. Each is small and
// linear in what it measures, so the gate stays cheap.

// Grown in one loop, walked in a loop round a walk (near cost-fresh-nested
// and cost-fresh-nested-sort, which grow `ys` in nested loops).
function pairs(xs) /* cost linear(xs.length) */ {
  const ys = []; if (!((Array.isArray(ys) && ys.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type ys: i64[] failed (fresh.kava, line 9)");
  for (const a of xs) ys.push($kava_i64(a + 1, "`+`", "fresh.kava, line 10, column 33"));
  let t = 0; if (!($kava_is_i64(t))) $kava_fail("kava: type t: i64 failed (fresh.kava, line 11)");
  for (let i = 0; i < 3; (i = $kava_i64(i + 1, "`++`", "fresh.kava, line 12, column 32"), i - 1)) {
    for (const y of ys) t = $kava_i64(t + ( $kava_i64(i + y, "`+`", "fresh.kava, line 13, column 32")), "`+=`", "fresh.kava, line 13, column 27");
  }
  { const result = t; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (fresh.kava, line 8)"); return result; }
}
function $kava_size_pairs(n) {
  return [Array.from({ length: n }, (_, i) => i)];
}

// A row made fresh on each pass, so only the inner loop grows it, and
// walked: a fresh array is taken as n long, so the walk is n a pass.
function rows(xs) /* cost quadratic(xs.length) */ {
  let t = 0; if (!($kava_is_i64(t))) $kava_fail("kava: type t: i64 failed (fresh.kava, line 24)");
  const one = 1; if (!($kava_is_i64(one))) $kava_fail("kava: type one: i64 failed (fresh.kava, line 25)");
  for (const a of xs) {
    const row = []; if (!((Array.isArray(row) && row.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type row: i64[] failed (fresh.kava, line 27)");
    for (const b of [one, 2, 3]) row.push($kava_i64(a + b, "`+`", "fresh.kava, line 28, column 45"));
    for (const r of row) t = $kava_i64(t + ( r), "`+=`", "fresh.kava, line 29, column 28");
  }
  { const result = t; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (fresh.kava, line 23)"); return result; }
}
function $kava_size_rows(n) {
  return [Array.from({ length: n }, (_, i) => i)];
}

// A counter stepped by `++` in one loop is sized by that loop (near
// cost-fresh-self-counter, `n = n + 1` in nested loops).
function counted(xs) /* cost linear(xs.length) */ {
  let n = 0; if (!($kava_is_i64(n))) $kava_fail("kava: type n: i64 failed (fresh.kava, line 40)");
  for (const a of xs) (n = $kava_i64(n + 1, "`++`", "fresh.kava, line 41, column 24"), n - 1);
  let t = 0; if (!($kava_is_i64(t))) $kava_fail("kava: type t: i64 failed (fresh.kava, line 42)");
  for (let i = 0; i < n; (i = $kava_i64(i + 1, "`++`", "fresh.kava, line 43, column 32"), i - 1)) t = $kava_i64(t + ( i), "`+=`", "fresh.kava, line 43, column 38");
  { const result = t; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (fresh.kava, line 39)"); return result; }
}
function $kava_size_counted(n) {
  return [Array.from({ length: n }, (_, i) => i)];
}

// Written from itself once, outside any loop (near cost-fresh-self-concat),
// and grown by a push in a loop, not a callback (near
// cost-fresh-callback-push).
function joined(xs) /* cost linear(xs.length) */ {
  let ys = []; if (!((Array.isArray(ys) && ys.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type ys: i64[] failed (fresh.kava, line 54)");
  for (const a of xs) ys.push(a);
  ys = ys.concat(ys);
  let t = 0; if (!($kava_is_i64(t))) $kava_fail("kava: type t: i64 failed (fresh.kava, line 57)");
  for (const y of ys) t = $kava_i64(t + ( y), "`+=`", "fresh.kava, line 58, column 25");
  { const result = t; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (fresh.kava, line 53)"); return result; }
}
function $kava_size_joined(n) {
  return [Array.from({ length: n }, (_, i) => i)];
}

// A buffer declared once and reset to `[]` as its loop body's first
// statement, so only the inner loop grows it; walked as `rows` walks
// its row.
function reset(xs) /* cost quadratic(xs.length) */ {
  let buf = []; if (!((Array.isArray(buf) && buf.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type buf: i64[] failed (fresh.kava, line 69)");
  let t = 0; if (!($kava_is_i64(t))) $kava_fail("kava: type t: i64 failed (fresh.kava, line 70)");
  const one = 1; if (!($kava_is_i64(one))) $kava_fail("kava: type one: i64 failed (fresh.kava, line 71)");
  for (const a of xs) {
    buf = [];
    for (const b of [one, 2, 3]) buf.push($kava_i64(a + b, "`+`", "fresh.kava, line 74, column 45"));
    for (const v of buf) t = $kava_i64(t + ( v), "`+=`", "fresh.kava, line 75, column 28");
  }
  { const result = t; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (fresh.kava, line 68)"); return result; }
}
function $kava_size_reset(n) {
  return [Array.from({ length: n }, (_, i) => i)];
}

// Overwritten by index below its length, in nested loops (near
// cost-fresh-index-overwrite and cost-fresh-index-sparse).
function overwritten(xs) /* cost linear(xs.length) */ {
  const out = []; if (!((Array.isArray(out) && out.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type out: i64[] failed (fresh.kava, line 86)");
  for (const x of xs) out.push(0);
  for (let r = 0; r < 2; (r = $kava_i64(r + 1, "`++`", "fresh.kava, line 88, column 32"), r - 1)) {
    for (let i = 0; i < out.length; (i = $kava_i64(i + 1, "`++`", "fresh.kava, line 89, column 43"), i - 1)) $kava_slot(out, (i), "`[]`", "fresh.kava, line 89, column 50").item = $kava_i64($kava_item(out, (i), "`[]`", "fresh.kava, line 89, column 59") + r, "`+`", "fresh.kava, line 89, column 63");
  }
  let t = 0; if (!($kava_is_i64(t))) $kava_fail("kava: type t: i64 failed (fresh.kava, line 91)");
  for (const v of out) t = $kava_i64(t + ( v), "`+=`", "fresh.kava, line 92, column 26");
  { const result = t; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (fresh.kava, line 85)"); return result; }
}
function $kava_size_overwritten(n) {
  return [Array.from({ length: n }, (_, i) => i)];
}

// Grown once a trip of one loop, one value a push, and read through an
// alias that grows nothing (near cost-fresh-alias-push).
function spread(xs) /* cost linear(xs.length) */ {
  const b = []; if (!((Array.isArray(b) && b.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type b: i64[] failed (fresh.kava, line 102)");
  for (const x of xs) b.push(x);
  const a = b;
  let t = 0; if (!($kava_is_i64(t))) $kava_fail("kava: type t: i64 failed (fresh.kava, line 105)");
  for (const v of a) t = $kava_i64(t + ( v), "`+=`", "fresh.kava, line 106, column 24");
  { const result = t; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (fresh.kava, line 101)"); return result; }
}
function $kava_size_spread(n) {
  return [Array.from({ length: n }, (_, i) => i)];
}

// Read in a callback as a receiver alone (near cost-fresh-captured).
function looked_up(xs) /* cost linear(xs.length) */ {
  const b = []; if (!((Array.isArray(b) && b.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type b: i64[] failed (fresh.kava, line 115)");
  for (const x of xs) b.push(x);
  xs.map((x) => b.length);
  let t = 0; if (!($kava_is_i64(t))) $kava_fail("kava: type t: i64 failed (fresh.kava, line 118)");
  for (const v of b) t = $kava_i64(t + ( v), "`+=`", "fresh.kava, line 119, column 24");
  { const result = t; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (fresh.kava, line 114)"); return result; }
}
function $kava_size_looked_up(n) {
  return [Array.from({ length: n }, (_, i) => i)];
}

console.log(pairs([1, 2, 3]));
console.log(rows([1, 2, 3]));
console.log(counted([1, 2, 3]));
console.log(joined([1, 2, 3]));
console.log(reset([1, 2, 3]));
console.log(overwritten([1, 2, 3]));
console.log(spread([1, 2, 3]));
console.log(looked_up([1, 2, 3]));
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
