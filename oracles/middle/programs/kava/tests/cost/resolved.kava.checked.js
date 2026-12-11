// The near misses of the sixth pass's cost lies: an element read but not
// called, a function called by its name, and, before the loop, a copy of the
// walked array stored, its length set in a Map, an element written into
// another array, a helper that stores only a length, and a plain alias.
function weigh(v) {
  { const result = $kava_i64(v + 1, "`+`", "resolved.kava, line 6, column 12"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (resolved.kava, line 5)"); return result; }
}

function stashed(xs) /* cost linear(xs.length) */ {
  const keep = []; if (!((Array.isArray(keep) && keep.every(($kava_item_1) => (Array.isArray($kava_item_1) && $kava_item_1.every(($kava_item_2) => $kava_is_i64($kava_item_2))))))) $kava_fail("kava: type keep: i64[][] failed (resolved.kava, line 10)");
  const lengths = []; if (!((Array.isArray(lengths) && lengths.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type lengths: i64[] failed (resolved.kava, line 11)");
  const m = new Map(); if (!((m instanceof Map && Array.from(m).every(([$kava_key_1, $kava_value_1]) => $kava_is_i64($kava_key_1) && $kava_is_i64($kava_value_1))))) $kava_fail("kava: type m: Map<i64, i64> failed (resolved.kava, line 12)");
  const firsts = [0]; if (!((Array.isArray(firsts) && firsts.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type firsts: i64[] failed (resolved.kava, line 13)");
  const alias = xs;
  keep.push([...xs]);
  m.set(0, xs.length);
  $kava_slot(firsts, (0), "`[]`", "resolved.kava, line 17, column 9").item = $kava_item(xs, (0), "`[]`", "resolved.kava, line 17, column 17");
  note(xs);
  const fs = [1]; if (!((Array.isArray(fs) && fs.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type fs: i64[] failed (resolved.kava, line 19)");
  let s = 0; if (!($kava_is_i64(s))) $kava_fail("kava: type s: i64 failed (resolved.kava, line 20)");
  for (let i = 0; i < alias.length; (i = $kava_i64(i + 1, "`++`", "resolved.kava, line 21, column 43"), i - 1)) s = $kava_i64(s + ( $kava_i64($kava_i64(weigh($kava_item(fs, (0), "`[]`", "resolved.kava, line 21, column 60")) + keep.length, "`+`", "resolved.kava, line 21, column 65") + m.size, "`+`", "resolved.kava, line 21, column 79")), "`+=`", "resolved.kava, line 21, column 49");
  { const result = $kava_i64(s + $kava_item(firsts, (0), "`[]`", "resolved.kava, line 22, column 20"), "`+`", "resolved.kava, line 22, column 12"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (resolved.kava, line 9)"); return result; }
  function note(a) {
    lengths.push(a.length);
  }
{ const result = undefined; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (resolved.kava, line 9)"); } }

function $kava_size_stashed(n) {
  return [Array.from({ length: n }, (_, i) => i)];
}

console.log(stashed([1, 2, 3]));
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
