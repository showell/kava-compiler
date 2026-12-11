// The near misses of nested arrays: an item of a claimed array that is read
// at an index but never walked, and a literal written out in a loop's head
// walked inside a loop over the claimed array. Neither walks a row, whose
// length no claim names. Rows stored into a holder that is walked but
// whose rows are only indexed, a fresh row stored and walked, and an unclaimed
// helper that walks its parameter but no item.
function firsts(grid) /* cost linear(grid.length) */ {
  let t = 0; if (!($kava_is_i64(t))) $kava_fail("kava: type t: i64 failed (nested.kava, line 8)");
  for (const row of grid) t = $kava_i64(t + ( $kava_item(row, (0), "`[]`", "nested.kava, line 9, column 35")), "`+=`", "nested.kava, line 9, column 29");
  { const result = t; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (nested.kava, line 7)"); return result; }
}

function $kava_size_firsts(n) {
  return [Array.from({ length: n }, () => [1, 2])];
}

function pairs(grid) /* cost linear(grid.length) */ {
  let t = 0; if (!($kava_is_i64(t))) $kava_fail("kava: type t: i64 failed (nested.kava, line 18)");
  for (const row of grid) {
    const first = 0; if (!($kava_is_i32(first))) $kava_fail("kava: type first: i32 failed (nested.kava, line 20)");
    for (const d of [first, 1]) t = $kava_i64(t + ( $kava_item(row, (d), "`[]`", "nested.kava, line 21, column 41")), "`+=`", "nested.kava, line 21, column 35");
  }
  { const result = t; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (nested.kava, line 17)"); return result; }
}

function $kava_size_pairs(n) {
  return [Array.from({ length: n }, () => [1, 2])];
}

function stacked(grid) /* cost linear(grid.length) */ {
  let t = 0; if (!($kava_is_i64(t))) $kava_fail("kava: type t: i64 failed (nested.kava, line 31)");
  const g2 = []; if (!((Array.isArray(g2) && g2.every(($kava_item_1) => (Array.isArray($kava_item_1) && $kava_item_1.every(($kava_item_2) => $kava_is_i64($kava_item_2))))))) $kava_fail("kava: type g2: i64[][] failed (nested.kava, line 32)");
  for (const row of grid) g2.push(row);
  for (const r of g2) t = $kava_i64(t + ( $kava_item(r, (0), "`[]`", "nested.kava, line 34, column 29")), "`+=`", "nested.kava, line 34, column 25");
  const h = new Map(); if (!((h instanceof Map && Array.from(h).every(([$kava_key_1, $kava_value_1]) => $kava_is_i64($kava_key_1) && (Array.isArray($kava_value_1) && $kava_value_1.every(($kava_item_2) => $kava_is_i64($kava_item_2))))))) $kava_fail("kava: type h: Map<i64, i64[]> failed (nested.kava, line 35)");
  h.set(0, [1, 2]);
  const first = $kava_held(h.get(0), "`get`", "nested.kava, line 37, column 19");
  for (const c of first) t = $kava_i64(t + ( c), "`+=`", "nested.kava, line 38, column 28");
  { const result = t; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (nested.kava, line 30)"); return result; }
}

function $kava_size_stacked(n) {
  return [Array.from({ length: n }, () => [1, 2])];
}

function count(g) {
  let t = 0; if (!($kava_is_i64(t))) $kava_fail("kava: type t: i64 failed (nested.kava, line 47)");
  for (const r of g) t = $kava_i64(t + ( $kava_item(r, (0), "`[]`", "nested.kava, line 48, column 28")), "`+=`", "nested.kava, line 48, column 24");
  { const result = t; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (nested.kava, line 46)"); return result; }
}

function counted(grid) /* cost linear(grid.length) */ {
  { const result = count(grid); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (nested.kava, line 52)"); return result; }
}

function $kava_size_counted(n) {
  return [Array.from({ length: n }, () => [1, 2])];
}

console.log(firsts([[1, 2], [3, 4]]), pairs([[1, 2], [3, 4]]), stacked([[1, 2]]), counted([[1, 2]]));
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
