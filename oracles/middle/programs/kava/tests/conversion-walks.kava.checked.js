// A loop whose call is one of kava's conversions (`divTrunc`, `toI64`) is
// planned by LoopInvariants (x86/roc/LoopInvariants.roc,
// `is_conversion_call`): the conversion runs no code of the program, so the
// walk around it is counted (x86/roc/CountedWalks.roc) and its place is an
// Integer counter. nibble's `for (const place of places)` is one. Beside it,
// the near misses that stay unplanned: a walk calling the program's own
// function (not inlined: it calls another), and a walk whose conversion's
// argument is made with a jump, which lands between the conversion's name
// and its call. x86/remarks.shale holds the plans (`conversion-walks.kava.facts`).
function quartered(places, program) {
  let total = 0; if (!($kava_is_i64(total))) $kava_fail("kava: type total: i64 failed (conversion-walks.kava, line 11)");
  for (const place of places) total = $kava_i64(total + ($kava_rem_i64($kava_div_i64(program, place, "`divTrunc`", "conversion-walks.kava, line 12, column 48") , 4, "`%`", "conversion-walks.kava, line 12, column 73")), "`+`", "conversion-walks.kava, line 12, column 45");
  { const result = total; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (conversion-walks.kava, line 10)"); return result; }
}

function widened(places) {
  let total = 0; if (!($kava_is_i64(total))) $kava_fail("kava: type total: i64 failed (conversion-walks.kava, line 17)");
  for (const place of places) total = $kava_i64(total + $kava_i64((place) * 3, "`*`", "conversion-walks.kava, line 18, column 60"), "`+`", "conversion-walks.kava, line 18, column 45");
  { const result = total; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (conversion-walks.kava, line 16)"); return result; }
}

// Near misses.
function inner(x) {
  { const result = $kava_i64(x + 1, "`+`", "conversion-walks.kava, line 24, column 12"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (conversion-walks.kava, line 23)"); return result; }
}

function outer(x) {
  { const result = $kava_i64(inner(x) * 2, "`*`", "conversion-walks.kava, line 28, column 19"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (conversion-walks.kava, line 27)"); return result; }
}

function called(places) {
  let total = 0; if (!($kava_is_i64(total))) $kava_fail("kava: type total: i64 failed (conversion-walks.kava, line 32)");
  for (const place of places) total = $kava_i64(total + outer(place), "`+`", "conversion-walks.kava, line 33, column 45");
  { const result = total; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (conversion-walks.kava, line 31)"); return result; }
}

function chosen(places, k) {
  let total = 0; if (!($kava_is_i64(total))) $kava_fail("kava: type total: i64 failed (conversion-walks.kava, line 38)");
  for (const place of places) total = $kava_i64(total + $kava_div_i64(place, k > 0 ? k : 1, "`divTrunc`", "conversion-walks.kava, line 39, column 47"), "`+`", "conversion-walks.kava, line 39, column 45");
  { const result = total; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (conversion-walks.kava, line 37)"); return result; }
}

const places = [1024, 256, 64, 16, 4, 1]; if (!((Array.isArray(places) && places.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type places: i64[] failed (conversion-walks.kava, line 43)");
const empty = []; if (!((Array.isArray(empty) && empty.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type empty: i64[] failed (conversion-walks.kava, line 44)");
console.log(quartered(places, 2730), quartered(places, 4095), quartered(empty, 7));
console.log(quartered([-7, 3, -1], -9007199254740991), quartered([9007199254740991], 9007199254740991));
console.log(widened([2147483647, -2147483648, 0]), widened([]));
console.log(called(places), called(empty), chosen(places, 3), chosen(places, 0), chosen(empty, 2));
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
