// The near misses of the loop starts kava can't prove at least 0
// (kava/tests/refused/cost-floor-*): a counting-up counter's remainder
// plus 1, a floored parameter plus 1, a local holding a counter, a
// remainder by a negative divisor, a fraction's remainder, a chain of
// locals, a counter stepped by 2, and a down-loop's floor in a local.
function remainder(cells, width) /* cost quadratic(cells.length + width) */ {
  let count = 0; if (!($kava_is_i64(count))) $kava_fail("kava: type count: i64 failed (floors.kava, line 7)");
  const cell_count = cells.length; if (!($kava_is_i64(cell_count))) $kava_fail("kava: type cell_count: i64 failed (floors.kava, line 8)");
  for (let i = 0; i < cell_count; (i = $kava_i64(i + 1, "`++`", "floors.kava, line 9, column 41"), i - 1)) {
    const left = $kava_rem_i64(i , width, "`%`", "floors.kava, line 10, column 25"); if (!($kava_is_i64(left))) $kava_fail("kava: type left: i64 failed (floors.kava, line 10)");
    for (let right = $kava_i64(left + 1, "`+`", "floors.kava, line 11, column 32"); right < width; (right = $kava_i64(right + 1, "`++`", "floors.kava, line 11, column 57"), right - 1)) (count = $kava_i64(count + 1, "`++`", "floors.kava, line 11, column 66"), count - 1);
  }
  { const result = count; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (floors.kava, line 6)"); return result; }
}

function $kava_size_remainder(n) {
  const width = n / 8;
  const cells = [];
  for (let i = 0; i < 7 * width; i++) cells.push(true);
  return [cells, width];
}

function required(xs, k) /* cost linear(xs.length) */ {
  let count = 0; if (!($kava_is_i64(count))) $kava_fail("kava: type count: i64 failed (floors.kava, line 24)");
  for (let j = $kava_i64(k + 1, "`+`", "floors.kava, line 25, column 23"); j < xs.length; (j = $kava_i64(j + 1, "`++`", "floors.kava, line 25, column 44"), j - 1)) (count = $kava_i64(count + 1, "`++`", "floors.kava, line 25, column 53"), count - 1);
  { const result = count; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (floors.kava, line 23)"); return result; }
}

function $kava_size_required(n) {
  return [Array.from({ length: n }, (_, i) => i), 0];
}

function held(xs) /* cost quadratic(xs.length) */ {
  let count = 0; if (!($kava_is_i64(count))) $kava_fail("kava: type count: i64 failed (floors.kava, line 34)");
  const n = xs.length; if (!($kava_is_i64(n))) $kava_fail("kava: type n: i64 failed (floors.kava, line 35)");
  for (let i = 0; i < n; (i = $kava_i64(i + 1, "`++`", "floors.kava, line 36, column 32"), i - 1)) {
    const left = i; if (!($kava_is_i64(left))) $kava_fail("kava: type left: i64 failed (floors.kava, line 37)");
    for (let j = left; j < n; (j = $kava_i64(j + 1, "`++`", "floors.kava, line 38, column 37"), j - 1)) (count = $kava_i64(count + 1, "`++`", "floors.kava, line 38, column 46"), count - 1);
  }
  { const result = count; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (floors.kava, line 33)"); return result; }
}

function $kava_size_held(n) {
  return [Array.from({ length: n }, (_, i) => i)];
}

function divisor(cells, width) /* cost quadratic(cells.length + width) */ {
  let count = 0; if (!($kava_is_i64(count))) $kava_fail("kava: type count: i64 failed (floors.kava, line 48)");
  const cell_count = cells.length; if (!($kava_is_i64(cell_count))) $kava_fail("kava: type cell_count: i64 failed (floors.kava, line 49)");
  for (let i = 0; i < cell_count; (i = $kava_i64(i + 1, "`++`", "floors.kava, line 50, column 41"), i - 1)) {
    const left = $kava_rem_i64(i , ($kava_i64(0 - width, "`-`", "floors.kava, line 51, column 30")), "`%`", "floors.kava, line 51, column 25"); if (!($kava_is_i64(left))) $kava_fail("kava: type left: i64 failed (floors.kava, line 51)");
    for (let right = $kava_i64(left + 1, "`+`", "floors.kava, line 52, column 32"); right < width; (right = $kava_i64(right + 1, "`++`", "floors.kava, line 52, column 57"), right - 1)) (count = $kava_i64(count + 1, "`++`", "floors.kava, line 52, column 66"), count - 1);
  }
  { const result = count; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (floors.kava, line 47)"); return result; }
}

function $kava_size_divisor(n) {
  const width = n / 8;
  const cells = [];
  for (let i = 0; i < 7 * width; i++) cells.push(true);
  return [cells, width];
}

function fraction(n, x, w) /* cost linear(n) */ {
  let count = 0; if (!(typeof count === "number")) $kava_fail("kava: type count: number failed (floors.kava, line 65)");
  const start = x % w; if (!(typeof start === "number")) $kava_fail("kava: type start: number failed (floors.kava, line 66)");
  for (let j = start; j < n; j++) count++;
  { const result = count; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (floors.kava, line 64)"); return result; }
}

function $kava_size_fraction(n) {
  return [n, 3, 2.5];
}

function chained(n) /* cost linear(n) */ {
  let count = 0; if (!($kava_is_i64(count))) $kava_fail("kava: type count: i64 failed (floors.kava, line 76)");
  const b = 1; if (!($kava_is_i64(b))) $kava_fail("kava: type b: i64 failed (floors.kava, line 77)");
  const a = $kava_i64(b + 1, "`+`", "floors.kava, line 78, column 20"); if (!($kava_is_i64(a))) $kava_fail("kava: type a: i64 failed (floors.kava, line 78)");
  for (let j = a; j < n; (j = $kava_i64(j + 1, "`++`", "floors.kava, line 79, column 32"), j - 1)) (count = $kava_i64(count + 1, "`++`", "floors.kava, line 79, column 41"), count - 1);
  { const result = count; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (floors.kava, line 75)"); return result; }
}

function $kava_size_chained(n) {
  return [n];
}

function stepped(n) /* cost quadratic(n) */ {
  let count = 0; if (!($kava_is_i64(count))) $kava_fail("kava: type count: i64 failed (floors.kava, line 88)");
  for (let i = 0; i < n; i = $kava_i64(i + ( 2), "`+=`", "floors.kava, line 89, column 33")) {
    for (let j = i; j < n; (j = $kava_i64(j + 1, "`++`", "floors.kava, line 90, column 34"), j - 1)) (count = $kava_i64(count + 1, "`++`", "floors.kava, line 90, column 43"), count - 1);
  }
  { const result = count; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (floors.kava, line 87)"); return result; }
}

function $kava_size_stepped(n) {
  return [n];
}

function down(n) /* cost linear(n) */ {
  let count = 0; if (!($kava_is_i64(count))) $kava_fail("kava: type count: i64 failed (floors.kava, line 100)");
  const low = $kava_rem_i64(n , 3, "`%`", "floors.kava, line 101, column 22"); if (!($kava_is_i64(low))) $kava_fail("kava: type low: i64 failed (floors.kava, line 101)");
  for (let i = n; i > low; (i = $kava_i64(i - 1, "`--`", "floors.kava, line 102, column 34"), i + 1)) (count = $kava_i64(count + 1, "`++`", "floors.kava, line 102, column 43"), count - 1);
  { const result = count; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (floors.kava, line 99)"); return result; }
}

function $kava_size_down(n) {
  return [n];
}

console.log(remainder([true, true, true, true, true, true], 3), required([1, 2, 3], 0), held([1, 2, 3]));
console.log(divisor([true, true, true, true, true, true], 3), fraction(4, 3, 2.5), chained(4), stepped(4), down(5));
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
