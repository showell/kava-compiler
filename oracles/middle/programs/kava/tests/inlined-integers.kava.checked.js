// An inlined callee's typed integer parameter is an integer slot of its
// caller (x86/roc/Lowering.roc, `inlined_integers`): nibble's
// `step(run, divTrunc(program, place) % 4)` keeps `run` an Integer all
// through the inlined body, where it was a double. Each kept case is taken
// to its type's edge; beside them the near misses, which stay as they were:
// a `number` parameter given fractions, and one given whole numbers, which
// stays a double. x86/remarks.shale holds the facts
// (`inlined-integers.kava.facts`).
function step(run, op) {
  if (run > 3) { const result = run; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (inlined-integers.kava, line 9)"); return result; }
  if (op === 1 && run === 0) { const result = 4; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (inlined-integers.kava, line 9)"); return result; }
  if (op === 2) { const result = $kava_i64(run - 1, "`-`", "inlined-integers.kava, line 12, column 28"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (inlined-integers.kava, line 9)"); return result; }
  if (op === 3) { const result = $kava_rem_i64(run , 2, "`%`", "inlined-integers.kava, line 13, column 28"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (inlined-integers.kava, line 9)"); return result; }
  { const result = run; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (inlined-integers.kava, line 9)"); return result; }
}

function walked(places, program, start) {
  let run = start; if (!($kava_is_i64(run))) $kava_fail("kava: type run: i64 failed (inlined-integers.kava, line 18)");
  for (const place of places) run = step(run, $kava_rem_i64($kava_div_i64(program, place, "`divTrunc`", "inlined-integers.kava, line 19, column 47") , 4, "`%`", "inlined-integers.kava, line 19, column 72"));
  { const result = run; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (inlined-integers.kava, line 17)"); return result; }
}

function narrow(x, y) {
  { const result = $kava_i32($kava_i32(x * y, "`*`", "inlined-integers.kava, line 24, column 12") - x, "`-`", "inlined-integers.kava, line 24, column 16"); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (inlined-integers.kava, line 23)"); return result; }
}

function narrowed(n) {
  let total = 0; if (!($kava_is_i32(total))) $kava_fail("kava: type total: i32 failed (inlined-integers.kava, line 28)");
  for (let i = 0; i < n; (i = $kava_i32(i + 1, "`++`", "inlined-integers.kava, line 29, column 32"), i - 1)) total = $kava_i32(narrow(total, 1) + narrow(i, 2), "`+`", "inlined-integers.kava, line 29, column 61");
  { const result = total; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (inlined-integers.kava, line 27)"); return result; }
}

function edge(x) {
  { const result = $kava_i64(x - 1, "`-`", "inlined-integers.kava, line 34, column 12"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (inlined-integers.kava, line 33)"); return result; }
}

function edges(n, top) {
  let last = 0; if (!($kava_is_i64(last))) $kava_fail("kava: type last: i64 failed (inlined-integers.kava, line 38)");
  for (let i = 0; i < n; (i = $kava_i64(i + 1, "`++`", "inlined-integers.kava, line 39, column 32"), i - 1)) last = $kava_i64(edge($kava_i64(top - i, "`-`", "inlined-integers.kava, line 39, column 52")) + edge($kava_i64($kava_i64(-top, "`-`", "inlined-integers.kava, line 39, column 64") + 1, "`+`", "inlined-integers.kava, line 39, column 69")), "`+`", "inlined-integers.kava, line 39, column 57");
  { const result = last; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (inlined-integers.kava, line 37)"); return result; }
}

// Near misses.
function half(x) {
  { const result = x / 2; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (inlined-integers.kava, line 44)"); return result; }
}

function halves(n) {
  let total = 0.5; if (!(typeof total === "number")) $kava_fail("kava: type total: number failed (inlined-integers.kava, line 49)");
  for (let i = 0; i < n; (i = $kava_i64(i + 1, "`++`", "inlined-integers.kava, line 50, column 32"), i - 1)) total = half(total) + 0.25;
  { const result = total; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (inlined-integers.kava, line 48)"); return result; }
}

function scaled(x) {
  { const result = x * 3; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (inlined-integers.kava, line 54)"); return result; }
}

function wholes(n) {
  let total = 0; if (!(typeof total === "number")) $kava_fail("kava: type total: number failed (inlined-integers.kava, line 59)");
  for (let i = 0; i < n; (i = $kava_i64(i + 1, "`++`", "inlined-integers.kava, line 60, column 32"), i - 1)) total = scaled((i)) + total;
  { const result = total; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (inlined-integers.kava, line 58)"); return result; }
}

const places = [1024, 256, 64, 16, 4, 1]; if (!((Array.isArray(places) && places.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type places: i64[] failed (inlined-integers.kava, line 64)");
console.log(walked(places, 2730, 0), walked(places, 4095, 3), walked(places, 1365, 9), walked([], 5, -2));
console.log(narrowed(0), narrowed(3), narrowed(46340));
console.log(edges(0, 9007199254740991), edges(2, 9007199254740991), edges(1, -9007199254740990));
console.log(halves(0), halves(3), wholes(0), wholes(4));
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
