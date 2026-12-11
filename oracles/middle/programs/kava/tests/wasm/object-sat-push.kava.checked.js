// The SAT race's push_watch (x86/kernels/sat_push.js, at tag parked/sat-race) at a small size,
// its constants written in place and `>>` and Math.max spelled with what
// wasm compiles: the arrays of one state object `st`, read out of its
// fields, grown and written back.
//
// Typed, an item read `xs[k]` is unknown until range proofs come, so `item`
// reads one through `slice`, whose result has the array's type, and `for
// ... of`, which gives its item that type; past the end it gives 0.
function item(xs, k) {
  for (const v of xs.slice(k, $kava_i32(k + 1, "`+`", "object-sat-push.kava, line 10, column 33"))) { const result = v; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (object-sat-push.kava, line 9)"); return result; }
  { const result = 0; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (object-sat-push.kava, line 9)"); return result; }
}
function filled(n, x) {
  const out = []; if (!((Array.isArray(out) && out.every(($kava_item_1) => $kava_is_i32($kava_item_1))))) $kava_fail("kava: type out: i32[] failed (object-sat-push.kava, line 14)");
  for (let i = 0; i < n; (i = $kava_i32(i + 1, "`++`", "object-sat-push.kava, line 15, column 32"), i - 1)) out.push(x);
  { const result = out; if (!((Array.isArray(result) && result.every(($kava_item_1) => $kava_is_i32($kava_item_1))))) $kava_fail("kava: type result: i32[] failed (object-sat-push.kava, line 13)"); return result; }
}
function push_watch(st, lit, blocker, cref) {
  const pool = st.pool; if (!((Array.isArray(pool) && pool.every(($kava_item_1) => $kava_is_i32($kava_item_1))))) $kava_fail("kava: type pool: i32[] failed (object-sat-push.kava, line 19)");
  const wofs = st.wofs; if (!((Array.isArray(wofs) && wofs.every(($kava_item_1) => $kava_is_i32($kava_item_1))))) $kava_fail("kava: type wofs: i32[] failed (object-sat-push.kava, line 20)");
  const n = item(st.wlen, lit); if (!($kava_is_i32(n))) $kava_fail("kava: type n: i32 failed (object-sat-push.kava, line 21)");
  const cap = item(st.wcap, lit); if (!($kava_is_i32(cap))) $kava_fail("kava: type cap: i32 failed (object-sat-push.kava, line 22)");
  if (n === cap) {
    const newcap = $kava_i32(2 * cap, "`*`", "object-sat-push.kava, line 24, column 27") > 4 ? $kava_i32(2 * cap, "`*`", "object-sat-push.kava, line 24, column 41") : 4; if (!($kava_is_i32(newcap))) $kava_fail("kava: type newcap: i32 failed (object-sat-push.kava, line 24)");
    const newofs = $kava_to_i32(pool.length, "object-sat-push.kava, line 25, column 25"); if (!($kava_is_i32(newofs))) $kava_fail("kava: type newofs: i32 failed (object-sat-push.kava, line 25)");
    if (n > 0) {
      const oldofs = item(wofs, lit); if (!($kava_is_i32(oldofs))) $kava_fail("kava: type oldofs: i32 failed (object-sat-push.kava, line 27)");
      for (let i = 0; i < $kava_i32(2 * n, "`*`", "object-sat-push.kava, line 28, column 34"); (i = $kava_i32(i + 1, "`++`", "object-sat-push.kava, line 28, column 40"), i - 1)) pool.push(item(pool, $kava_i32(oldofs + i, "`+`", "object-sat-push.kava, line 28, column 72")));
      for (let i = 0; i < $kava_i32(2 * ($kava_i32(newcap - n, "`-`", "object-sat-push.kava, line 29, column 44")), "`*`", "object-sat-push.kava, line 29, column 34"); (i = $kava_i32(i + 1, "`++`", "object-sat-push.kava, line 29, column 51"), i - 1)) pool.push(item(pool, $kava_i32(newofs + i, "`+`", "object-sat-push.kava, line 29, column 83")));
    } else {
      for (let i = 0; i < $kava_i32(2 * newcap, "`*`", "object-sat-push.kava, line 31, column 34"); (i = $kava_i32(i + 1, "`++`", "object-sat-push.kava, line 31, column 45"), i - 1)) pool.push(item(pool, i));
    }
    $kava_slot(wofs, (lit), "`[]`", "object-sat-push.kava, line 33, column 9").item = newofs;
    $kava_slot(st.wcap, (lit), "`[]`", "object-sat-push.kava, line 34, column 12").item = newcap;
  }
  const j = $kava_i32(item(wofs, lit) + $kava_i32(2 * n, "`*`", "object-sat-push.kava, line 36, column 38"), "`+`", "object-sat-push.kava, line 36, column 34"); if (!($kava_is_i32(j))) $kava_fail("kava: type j: i32 failed (object-sat-push.kava, line 36)");
  $kava_slot(pool, (j), "`[]`", "object-sat-push.kava, line 37, column 7").item = blocker;
  $kava_slot(pool, ($kava_i32(j + 1, "`+`", "object-sat-push.kava, line 38, column 10")), "`[]`", "object-sat-push.kava, line 38, column 7").item = cref;
  $kava_slot(st.wlen, (lit), "`[]`", "object-sat-push.kava, line 39, column 10").item = $kava_i32(n + 1, "`+`", "object-sat-push.kava, line 39, column 20");
}
function next_seed(seed) {
  { const result = $kava_rem_i32(($kava_i32($kava_i32(seed * 75, "`*`", "object-sat-push.kava, line 42, column 16") + 74, "`+`", "object-sat-push.kava, line 42, column 21")) , 65537, "`%`", "object-sat-push.kava, line 42, column 27"); if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (object-sat-push.kava, line 41)"); return result; }
}
function shifted(x, places) {
  let out = x; if (!($kava_is_i32(out))) $kava_fail("kava: type out: i32 failed (object-sat-push.kava, line 45)");
  for (let i = 0; i < places; (i = $kava_i32(i + 1, "`++`", "object-sat-push.kava, line 46, column 37"), i - 1)) out = $kava_div_i32($kava_i32(out - ($kava_rem_i32(out , 2, "`%`", "object-sat-push.kava, line 46, column 67")), "`-`", "object-sat-push.kava, line 46, column 60"), 2, "`divTrunc`", "object-sat-push.kava, line 46, column 47");
  { const result = out; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (object-sat-push.kava, line 44)"); return result; }
}
function main() {
  const lits = 60; if (!($kava_is_i32(lits))) $kava_fail("kava: type lits: i32 failed (object-sat-push.kava, line 50)");
  const st = { pool: $kava_edge_filled(filled)(8, 0), wofs: $kava_edge_filled(filled)(lits, 0), wlen: $kava_edge_filled(filled)(lits, 0), wcap: $kava_edge_filled(filled)(lits, 0) }; if (!(($kava_is_record(st, ["pool", "wofs", "wlen", "wcap"]) && (Array.isArray(st.pool) && st.pool.every(($kava_item_1) => $kava_is_i32($kava_item_1))) && (Array.isArray(st.wofs) && st.wofs.every(($kava_item_1) => $kava_is_i32($kava_item_1))) && (Array.isArray(st.wlen) && st.wlen.every(($kava_item_1) => $kava_is_i32($kava_item_1))) && (Array.isArray(st.wcap) && st.wcap.every(($kava_item_1) => $kava_is_i32($kava_item_1)))))) $kava_fail("kava: type st: { pool: i32[], wofs: i32[], wlen: i32[], wcap: i32[] } failed (object-sat-push.kava, line 51)");
  let seed = 4242; if (!($kava_is_i32(seed))) $kava_fail("kava: type seed: i32 failed (object-sat-push.kava, line 52)");
  let total = 0; if (!($kava_is_i64(total))) $kava_fail("kava: type total: i64 failed (object-sat-push.kava, line 53)");
  for (let r = 0; r < 4; (r = $kava_i32(r + 1, "`++`", "object-sat-push.kava, line 54, column 32"), r - 1)) {
    st.pool = $kava_edge_filled(filled)(8, 0);
    for (let l = 0; l < lits; (l = $kava_i32(l + 1, "`++`", "object-sat-push.kava, line 56, column 37"), l - 1)) {
      $kava_slot(st.wofs, (l), "`[]`", "object-sat-push.kava, line 57, column 14").item = 0;
      $kava_slot(st.wlen, (l), "`[]`", "object-sat-push.kava, line 58, column 14").item = 0;
      $kava_slot(st.wcap, (l), "`[]`", "object-sat-push.kava, line 59, column 14").item = 0;
    }
    for (let k = 0; k < 1200; (k = $kava_i32(k + 1, "`++`", "object-sat-push.kava, line 61, column 37"), k - 1)) {
      seed = $kava_edge_next_seed(next_seed)(seed);
      const gone = $kava_rem_i32($kava_edge_shifted(shifted)(seed, 6) , lits, "`%`", "object-sat-push.kava, line 63, column 42"); if (!($kava_is_i32(gone))) $kava_fail("kava: type gone: i32 failed (object-sat-push.kava, line 63)");
      if ($kava_edge_item(item)(st.wlen, gone) > 0) $kava_slot(st.wlen, (gone), "`[]`", "object-sat-push.kava, line 64, column 43").item = $kava_i32($kava_edge_item(item)(st.wlen, gone) - 1, "`-`", "object-sat-push.kava, line 64, column 72");
      $kava_edge_push_watch(push_watch)(st, $kava_rem_i32(seed , lits, "`%`", "object-sat-push.kava, line 65, column 27"), $kava_rem_i32($kava_edge_shifted(shifted)(seed, 4) , lits, "`%`", "object-sat-push.kava, line 65, column 52"), $kava_i32(1 + $kava_i32(5 * k, "`*`", "object-sat-push.kava, line 65, column 66"), "`+`", "object-sat-push.kava, line 65, column 62"));
    }
    const pool = st.pool; if (!((Array.isArray(pool) && pool.every(($kava_item_1) => $kava_is_i32($kava_item_1))))) $kava_fail("kava: type pool: i32[] failed (object-sat-push.kava, line 67)");
    total = $kava_rem_i64(($kava_i64($kava_i64($kava_i64(total + pool.length, "`+`", "object-sat-push.kava, line 68, column 20") + ($kava_edge_item(item)(pool, $kava_i32($kava_to_i32(pool.length, "object-sat-push.kava, line 68, column 53") - 1, "`-`", "object-sat-push.kava, line 68, column 72"))), "`+`", "object-sat-push.kava, line 68, column 34") + ($kava_edge_item(item)(st.wlen, $kava_rem_i32(seed , lits, "`%`", "object-sat-push.kava, line 68, column 105"))), "`+`", "object-sat-push.kava, line 68, column 78")) , 1000000007, "`%`", "object-sat-push.kava, line 68, column 115");
  }
  console.log(total);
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
function $kava_edge_item(f) {
  return (...$kava_a) => { if (!((Array.isArray($kava_a[0]) && $kava_a[0].every(($kava_item_1) => $kava_is_i32($kava_item_1))))) $kava_fail("kava: type xs: i32[] failed (object-sat-push.kava, line 9)"); if (!($kava_is_i32($kava_a[1]))) $kava_fail("kava: type k: i32 failed (object-sat-push.kava, line 9)"); return f(...$kava_a); };
}
function $kava_edge_filled(f) {
  return (...$kava_a) => { if (!($kava_is_i32($kava_a[0]))) $kava_fail("kava: type n: i32 failed (object-sat-push.kava, line 13)"); if (!($kava_is_i32($kava_a[1]))) $kava_fail("kava: type x: i32 failed (object-sat-push.kava, line 13)"); return f(...$kava_a); };
}
function $kava_edge_push_watch(f) {
  return (...$kava_a) => { if (!(($kava_is_record($kava_a[0], ["pool", "wofs", "wlen", "wcap"]) && (Array.isArray($kava_a[0].pool) && $kava_a[0].pool.every(($kava_item_1) => $kava_is_i32($kava_item_1))) && (Array.isArray($kava_a[0].wofs) && $kava_a[0].wofs.every(($kava_item_1) => $kava_is_i32($kava_item_1))) && (Array.isArray($kava_a[0].wlen) && $kava_a[0].wlen.every(($kava_item_1) => $kava_is_i32($kava_item_1))) && (Array.isArray($kava_a[0].wcap) && $kava_a[0].wcap.every(($kava_item_1) => $kava_is_i32($kava_item_1)))))) $kava_fail("kava: type st: { pool: i32[], wofs: i32[], wlen: i32[], wcap: i32[] } failed (object-sat-push.kava, line 18)"); if (!($kava_is_i32($kava_a[1]))) $kava_fail("kava: type lit: i32 failed (object-sat-push.kava, line 18)"); if (!($kava_is_i32($kava_a[2]))) $kava_fail("kava: type blocker: i32 failed (object-sat-push.kava, line 18)"); if (!($kava_is_i32($kava_a[3]))) $kava_fail("kava: type cref: i32 failed (object-sat-push.kava, line 18)"); return f(...$kava_a); };
}
function $kava_edge_next_seed(f) {
  return (...$kava_a) => { if (!($kava_is_i32($kava_a[0]))) $kava_fail("kava: type seed: i32 failed (object-sat-push.kava, line 41)"); return f(...$kava_a); };
}
function $kava_edge_shifted(f) {
  return (...$kava_a) => { if (!($kava_is_i32($kava_a[0]))) $kava_fail("kava: type x: i32 failed (object-sat-push.kava, line 44)"); if (!($kava_is_i32($kava_a[1]))) $kava_fail("kava: type places: i32 failed (object-sat-push.kava, line 44)"); return f(...$kava_a); };
}
