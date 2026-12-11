// Objects passed to functions and returned, `===` by identity, an object
// of many keys whose entries grow past 4, 8 and 16 (js-x86's capacities),
// and an object holding an object. The port names its record types by
// aliases, each exactly its definition.




function bump(c) {
  c.count = $kava_i32(c.count + ( 1), "`+=`", "object-functions.kava, line 10, column 11");
  { const result = c; if (!(($kava_is_record(result, ["count"]) && $kava_is_i32(result.count)))) $kava_fail("kava: type result: Counter failed (object-functions.kava, line 9)"); return result; }
}
function made(x, y) {
  { const result = { x: x, y: y, inner: { sum: $kava_i32(x + y, "`+`", "object-functions.kava, line 14, column 40") } }; if (!(($kava_is_record(result, ["x", "y", "inner"]) && $kava_is_i32(result.x) && $kava_is_i32(result.y) && ($kava_is_record(result.inner, ["sum"]) && $kava_is_i32(result.inner.sum))))) $kava_fail("kava: type result: Made failed (object-functions.kava, line 13)"); return result; }
}
function sum(st) {
  let t = 0; if (!($kava_is_i32(t))) $kava_fail("kava: type t: i32 failed (object-functions.kava, line 17)");
  for (const v of st.items) t = $kava_i32(t + v, "`+`", "object-functions.kava, line 18, column 35");
  { const result = $kava_i32(t + st.inner.sum, "`+`", "object-functions.kava, line 19, column 12"); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (object-functions.kava, line 16)"); return result; }
}
function main() {
  const c = { count: 0 }; if (!(($kava_is_record(c, ["count"]) && $kava_is_i32(c.count)))) $kava_fail("kava: type c: Counter failed (object-functions.kava, line 22)");
  const same = $kava_edge_bump(bump)($kava_edge_bump(bump)(c)); if (!(($kava_is_record(same, ["count"]) && $kava_is_i32(same.count)))) $kava_fail("kava: type same: Counter failed (object-functions.kava, line 23)");
  console.log(c.count, same === c ? "same" : "not", same !== c ? "not" : "same");
  const p = $kava_edge_made(made)(2, 3); if (!(($kava_is_record(p, ["x", "y", "inner"]) && $kava_is_i32(p.x) && $kava_is_i32(p.y) && ($kava_is_record(p.inner, ["sum"]) && $kava_is_i32(p.inner.sum))))) $kava_fail("kava: type p: Made failed (object-functions.kava, line 25)");
  const q = $kava_edge_made(made)(2, 3); if (!(($kava_is_record(q, ["x", "y", "inner"]) && $kava_is_i32(q.x) && $kava_is_i32(q.y) && ($kava_is_record(q.inner, ["sum"]) && $kava_is_i32(q.inner.sum))))) $kava_fail("kava: type q: Made failed (object-functions.kava, line 26)");
  console.log(p === q ? "same" : "not", p === p ? "same" : "not", p.inner.sum, q.x);
  const st = { items: [1, 2, 3], inner: p.inner }; if (!(($kava_is_record(st, ["items", "inner"]) && (Array.isArray(st.items) && st.items.every(($kava_item_1) => $kava_is_i32($kava_item_1))) && ($kava_is_record(st.inner, ["sum"]) && $kava_is_i32(st.inner.sum))))) $kava_fail("kava: type st: Stack failed (object-functions.kava, line 28)");
  console.log($kava_edge_sum(sum)(st));
  p.inner.sum = 100;
  console.log($kava_edge_sum(sum)(st), st.inner === p.inner ? "shared" : "apart");
  const wide = { k0: 0, k1: 1, k2: 2, k3: 3, k4: 4, k5: 5, k6: 6, k7: 7, k8: 8, k9: 9, k10: 10, k11: 11, k12: 12, k13: 13, k14: 14, k15: 15, k16: 16, k17: 17, last: "end" }; if (!(($kava_is_record(wide, ["k0", "k1", "k2", "k3", "k4", "k5", "k6", "k7", "k8", "k9", "k10", "k11", "k12", "k13", "k14", "k15", "k16", "k17", "last"]) && $kava_is_i32(wide.k0) && $kava_is_i32(wide.k1) && $kava_is_i32(wide.k2) && $kava_is_i32(wide.k3) && $kava_is_i32(wide.k4) && $kava_is_i32(wide.k5) && $kava_is_i32(wide.k6) && $kava_is_i32(wide.k7) && $kava_is_i32(wide.k8) && $kava_is_i32(wide.k9) && $kava_is_i32(wide.k10) && $kava_is_i32(wide.k11) && $kava_is_i32(wide.k12) && $kava_is_i32(wide.k13) && $kava_is_i32(wide.k14) && $kava_is_i32(wide.k15) && $kava_is_i32(wide.k16) && $kava_is_i32(wide.k17) && typeof wide.last === "string"))) $kava_fail("kava: type wide: Wide failed (object-functions.kava, line 32)");
  wide.k16 = $kava_i32(wide.k16 * 2, "`*`", "object-functions.kava, line 33, column 23");
  console.log(wide.k0, wide.k3, wide.k4, wide.k8, wide.k15, wide.k16, wide.k17, wide.last);
}
main();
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
function $kava_edge_bump(f) {
  return (...$kava_a) => { if (!(($kava_is_record($kava_a[0], ["count"]) && $kava_is_i32($kava_a[0].count)))) $kava_fail("kava: type c: Counter failed (object-functions.kava, line 9)"); return f(...$kava_a); };
}
function $kava_edge_made(f) {
  return (...$kava_a) => { if (!($kava_is_i32($kava_a[0]))) $kava_fail("kava: type x: i32 failed (object-functions.kava, line 13)"); if (!($kava_is_i32($kava_a[1]))) $kava_fail("kava: type y: i32 failed (object-functions.kava, line 13)"); return f(...$kava_a); };
}
function $kava_edge_sum(f) {
  return (...$kava_a) => { if (!(($kava_is_record($kava_a[0], ["items", "inner"]) && (Array.isArray($kava_a[0].items) && $kava_a[0].items.every(($kava_item_1) => $kava_is_i32($kava_item_1))) && ($kava_is_record($kava_a[0].inner, ["sum"]) && $kava_is_i32($kava_a[0].inner.sum))))) $kava_fail("kava: type st: Stack failed (object-functions.kava, line 16)"); return f(...$kava_a); };
}
