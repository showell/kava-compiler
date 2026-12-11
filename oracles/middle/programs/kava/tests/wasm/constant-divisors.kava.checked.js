// Divisions and remainders by literal divisors, which js-to-wasm makes by
// the divisor's way (x86/roc/ConstantDivisor.roc): a power of two's shift
// and mask, 1's, and any other size's division by a constant, over
// dividends of both signs on and either side of each divisor's multiples
// (a negative near miss among them) and at 2^53's edges; and a function put
// in line whose integer parameter stays an integer, as the Nibble race's
// `step` is. Each value is printed as text, where -0 is 0.
function rests(x) {
  { const result = $kava_rem_i64(x , 4, "`%`", "constant-divisors.kava, line 9, column 12") + "," + $kava_rem_i64(x , 2, "`%`", "constant-divisors.kava, line 9, column 26") + "," + $kava_rem_i64(x , 1, "`%`", "constant-divisors.kava, line 9, column 40") + "," + $kava_rem_i64(x , 7, "`%`", "constant-divisors.kava, line 9, column 54") + "," + $kava_rem_i64(x , 4096, "`%`", "constant-divisors.kava, line 9, column 68"); if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (constant-divisors.kava, line 8)"); return result; }
}
function quotients(x) {
  { const result = $kava_div_i64(x, 4, "`divTrunc`", "constant-divisors.kava, line 12, column 10") + "," + $kava_div_i64(x, 1, "`divTrunc`", "constant-divisors.kava, line 12, column 33") + "," + $kava_div_i64(x, 10, "`divTrunc`", "constant-divisors.kava, line 12, column 56") + "," + $kava_floor_div_i64(x, 4, "`divFloor`", "constant-divisors.kava, line 12, column 80") + "," + $kava_floor_div_i64(x, 3, "`divFloor`", "constant-divisors.kava, line 12, column 103"); if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (constant-divisors.kava, line 11)"); return result; }
}
function step(run, op) {
  if (run > 3) { const result = run; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (constant-divisors.kava, line 14)"); return result; }
  if (op === 1 && run === 0) { const result = 4; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (constant-divisors.kava, line 14)"); return result; }
  if (op === 2) { const result = $kava_i64(run - 1, "`-`", "constant-divisors.kava, line 17, column 28"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (constant-divisors.kava, line 14)"); return result; }
  if (op === 3) { const result = $kava_rem_i64(run , 2, "`%`", "constant-divisors.kava, line 18, column 28"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (constant-divisors.kava, line 14)"); return result; }
  { const result = run; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (constant-divisors.kava, line 14)"); return result; }
}
function machine(bits, places) {
  let run = $kava_div_i64(bits, 16, "`divTrunc`", "constant-divisors.kava, line 22, column 18"); if (!($kava_is_i64(run))) $kava_fail("kava: type run: i64 failed (constant-divisors.kava, line 22)");
  const program = $kava_rem_i64(bits , 16, "`%`", "constant-divisors.kava, line 23, column 29"); if (!($kava_is_i64(program))) $kava_fail("kava: type program: i64 failed (constant-divisors.kava, line 23)");
  for (const place of places) run = step(run, $kava_rem_i64($kava_div_i64(program, place, "`divTrunc`", "constant-divisors.kava, line 24, column 47") , 4, "`%`", "constant-divisors.kava, line 24, column 72"));
  { const result = run; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (constant-divisors.kava, line 21)"); return result; }
}
const near = [-4097, -4096, -4095, -9, -8, -7, -5, -4, -3, -2, -1, 0, 1, 2, 3, 4, 5, 7, 8, 9, 4095, 4096, 4097]; if (!((Array.isArray(near) && near.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type near: i64[] failed (constant-divisors.kava, line 27)");
const parts = []; if (!((Array.isArray(parts) && parts.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type parts: string[] failed (constant-divisors.kava, line 28)");
for (const x of near) parts.push(rests(x) + "/" + quotients(x));
console.log(parts.join(" "));
const edge = 9007199254740991; if (!($kava_is_i64(edge))) $kava_fail("kava: type edge: i64 failed (constant-divisors.kava, line 31)");
console.log(rests(edge), rests($kava_i64(-edge, "`-`", "constant-divisors.kava, line 32, column 32")), quotients(edge), quotients($kava_i64(-edge, "`-`", "constant-divisors.kava, line 32, column 67")));
const places = [4, 1]; if (!((Array.isArray(places) && places.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type places: i64[] failed (constant-divisors.kava, line 33)");
let total = 0; if (!($kava_is_i64(total))) $kava_fail("kava: type total: i64 failed (constant-divisors.kava, line 34)");
for (let bits = -64; bits < 64; (bits = $kava_i64(bits + 1, "`++`", "constant-divisors.kava, line 35, column 42"), bits - 1)) total = $kava_i64($kava_rem_i64(($kava_i64(total * 3, "`*`", "constant-divisors.kava, line 35, column 61")) , 1000003, "`%`", "constant-divisors.kava, line 35, column 66") + machine(bits, places), "`+`", "constant-divisors.kava, line 35, column 76");
console.log(total);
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
