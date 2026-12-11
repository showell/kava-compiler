// The near misses of adversarial pass 13's lies, each a shape the cost
// check reads: a rest at the top of `const [...r] = name`, a callback (an
// item) and a nested function (a row) taken by name, a helper copying its
// parameter by a top-level rest, an object pattern without a rest, and the ports of a
// pattern parameter (destructured in the body) and of default values
// (passed at every call). Adversarial pass 14's: a literal default in a
// loop's head, and the port of any other default (read, then tested in the
// body).
function rest_of(xs) /* cost linear(xs.length) */ {
  const [...r] = xs;
  { const result = $kava_i64(r.length + xs.length, "`+`", "shapes.kava, line 11, column 19"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (shapes.kava, line 9)"); return result; }
}

function $kava_size_rest_of(n) {
  return [Array.from({ length: n }, () => 1)];
}

function rows_by_name(xs) /* cost linear(xs.length) */ {
  let t = 0;
  xs.forEach((r) => {
    t = r;
  });
  { const result = xs.length; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (shapes.kava, line 18)"); return result; }
}

function $kava_size_rows_by_name(n) {
  return [Array.from({ length: n }, () => 1)];
}

function copied(g) {
  const [...r] = g;
  { const result = r.length; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (shapes.kava, line 30)"); return result; }
}

function copies(xs) /* cost linear(xs.length) */ {
  { const result = $kava_i64(copied(xs) + xs.length, "`+`", "shapes.kava, line 36, column 21"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (shapes.kava, line 35)"); return result; }
}

function $kava_size_copies(n) {
  return [Array.from({ length: n }, () => 1)];
}

function nested_first(grid) /* cost linear(grid.length) */ {
  function first(r) {
    { const result = $kava_item(r, (0), "`[]`", "shapes.kava, line 45, column 13"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (shapes.kava, line 44)"); return result; }
  }
  let t = 0; if (!($kava_is_i64(t))) $kava_fail("kava: type t: i64 failed (shapes.kava, line 47)");
  for (const row of grid) t = $kava_i64(t + ( first(row)), "`+=`", "shapes.kava, line 48, column 29");
  { const result = t; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (shapes.kava, line 43)"); return result; }
}

function $kava_size_nested_first(n) {
  return [Array.from({ length: n }, () => [1, 2])];
}

function object_named(xs) /* cost linear(xs.length) */ {
  const { 0: a } = xs;
  const c = [...xs]; if (!((Array.isArray(c) && c.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type c: i64[] failed (shapes.kava, line 58)");
  { const result = c.length; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (shapes.kava, line 56)"); return result; }
}

function $kava_size_object_named(n) {
  return [Array.from({ length: n }, () => 1)];
}

function head(xs) {
  const [a] = xs;
  return a;
}

function first_item(xs) /* cost constant */ {
  return head(xs);
}

function $kava_size_first_item(n) {
  return [Array.from({ length: n }, () => 1)];
}

function passed(a, c) {
  { const result = $kava_i64(c + a.length, "`+`", "shapes.kava, line 80, column 12"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (shapes.kava, line 79)"); return result; }
}

function passes(xs) /* cost linear(xs.length) */ {
  let t = 0; if (!($kava_is_i64(t))) $kava_fail("kava: type t: i64 failed (shapes.kava, line 84)");
  for (let i = 0; i < xs.length; (i = $kava_i64(i + 1, "`++`", "shapes.kava, line 85, column 40"), i - 1)) t = $kava_i64(t + ( passed(xs, xs.length)), "`+=`", "shapes.kava, line 85, column 46");
  { const result = t; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (shapes.kava, line 83)"); return result; }
}

function $kava_size_passes(n) {
  return [Array.from({ length: n }, () => 1)];
}

function given(xs, c) /* cost constant */ {
  return c + xs.length;
}

function $kava_size_given(n) {
  return [Array.from({ length: n }, () => 1), n];
}

function literal_default(grid) /* cost linear(grid.length) */ {
  let t = 0; if (!($kava_is_i64(t))) $kava_fail("kava: type t: i64 failed (shapes.kava, line 102)");
  for (const [a = 0] of grid) t = $kava_i64(t + ( a), "`+=`", "shapes.kava, line 103, column 33");
  { const result = t; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (shapes.kava, line 101)"); return result; }
}

function $kava_size_literal_default(n) {
  return [Array.from({ length: n }, () => [])];
}

function tested_default(grid) /* cost linear(grid.length) */ {
  const fallback = 0; if (!($kava_is_i64(fallback))) $kava_fail("kava: type fallback: i64 failed (shapes.kava, line 112)");
  let t = 0; if (!($kava_is_i64(t))) $kava_fail("kava: type t: i64 failed (shapes.kava, line 113)");
  for (const inner of grid) t = $kava_i64(t + ( inner.length > 0 ? $kava_item(inner, (0), "`[]`", "shapes.kava, line 114, column 58") : fallback), "`+=`", "shapes.kava, line 114, column 31");
  { const result = t; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (shapes.kava, line 111)"); return result; }
}

function $kava_size_tested_default(n) {
  return [Array.from({ length: n }, () => [])];
}

// A literal default on a pattern that binds no name: the near miss of
// refused/cost-pattern-default-unnamed.kava.
function unnamed_default(grid) /* cost linear(grid.length) */ {
  let t = 0; if (!($kava_is_i64(t))) $kava_fail("kava: type t: i64 failed (shapes.kava, line 125)");
  for (const [[] = ""] of grid) t = $kava_i64(t + ( 1), "`+=`", "shapes.kava, line 126, column 35");
  { const result = t; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (shapes.kava, line 124)"); return result; }
}

function $kava_size_unnamed_default(n) {
  return [Array.from({ length: n }, () => [])];
}

// A rest at the top of `const [...] = name` that binds no name: the near
// miss of refused/cost-rest-unnamed-nested.kava.
function unnamed_rest(xs) /* cost linear(xs.length) */ {
  const [a, ...[]] = xs;
  { const result = xs.length; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (shapes.kava, line 136)"); return result; }
}

function $kava_size_unnamed_rest(n) {
  return [Array.from({ length: n }, () => 1)];
}

console.log(
  literal_default([[], [2]]),
  unnamed_rest([1, 2, 3]),
  unnamed_default([[], []]),
  tested_default([[], [2]]),
  rest_of([1, 2, 3]),
  rows_by_name([1, 2, 3]),
  copies([1, 2, 3]),
  nested_first([[1, 2], [3]]),
  object_named([1, 2, 3]),
  first_item([4, 5]),
  passes([1, 2]),
  given([1, 2], 3),
);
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
