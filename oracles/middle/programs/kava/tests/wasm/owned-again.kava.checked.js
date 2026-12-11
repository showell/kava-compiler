// Ownership's free when a site runs again (wasm/roc/LowerOwned.roc's rule O2): a
// literal made in a loop whose passes PassReset.roc doesn't prove frees the
// value it made before, just ahead of making the next, when no live slot
// and no stack place may still hold it. Each loop pushes a number into an
// array made before it, so no pass hands its heap back. Each function pairs
// a value still held (kept) with a near miss that is freed; a free that was
// wrong would let the next blocks land on a value still read, and a sum
// would differ from node's.



// The sum of an array's items, each weighted by its place.
function weighed(a) {
  let t = 0; if (!(typeof t === "number")) $kava_fail("kava: type t: number failed (owned-again.kava, line 14)");
  for (let i = 0; i < a.length; (i = $kava_i64(i + 1, "`++`", "owned-again.kava, line 15, column 39"), i - 1)) t = t + $kava_item(a, (i), "`[]`", "owned-again.kava, line 15, column 52") * ($kava_i64(i + 1, "`+`", "owned-again.kava, line 15, column 69"));
  { const result = t; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (owned-again.kava, line 13)"); return result; }
}

function sumPair(p) {
  { const result = p.left + p.right * 3; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (owned-again.kava, line 19)"); return result; }
}

// `prev = cur; cur = [...]`: the earlier value lives on in `prev`, so it is
// kept; the scratch beside it is freed each pass.
function chained(n) {
  const sums = []; if (!((Array.isArray(sums) && sums.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type sums: number[] failed (owned-again.kava, line 26)");
  let prev = [0, 0]; if (!((Array.isArray(prev) && prev.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type prev: number[] failed (owned-again.kava, line 27)");
  let cur = [0, 0]; if (!((Array.isArray(cur) && cur.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type cur: number[] failed (owned-again.kava, line 28)");
  for (let i = 0; i < n; i++) {
    prev = cur;
    cur = [i, i * 2];
    const scratch = [i, i, i]; if (!((Array.isArray(scratch) && scratch.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type scratch: number[] failed (owned-again.kava, line 32)");
    sums.push(weighed(prev) + weighed(cur) + weighed(scratch));
  }
  { const result = weighed(sums) + weighed(prev); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (owned-again.kava, line 25)"); return result; }
}

// Pushed into an array made before the loop: it escapes and is kept; the
// scratch object is freed.
function gathered(n) {
  const all = []; if (!((Array.isArray(all) && all.every(($kava_item_1) => (Array.isArray($kava_item_1) && $kava_item_1.every(($kava_item_2) => typeof $kava_item_2 === "number")))))) $kava_fail("kava: type all: number[][] failed (owned-again.kava, line 41)");
  const sums = []; if (!((Array.isArray(sums) && sums.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type sums: number[] failed (owned-again.kava, line 42)");
  for (let i = 0; i < n; i++) {
    const row = [i, i + 1]; if (!((Array.isArray(row) && row.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type row: number[] failed (owned-again.kava, line 44)");
    all.push(row);
    const p = { left: i, right: i + 2 }; if (!(($kava_is_record(p, ["left", "right"]) && typeof p.left === "number" && typeof p.right === "number"))) $kava_fail("kava: type p: Pair failed (owned-again.kava, line 46)");
    sums.push(sumPair(p));
  }
  let t = weighed(sums); if (!(typeof t === "number")) $kava_fail("kava: type t: number failed (owned-again.kava, line 49)");
  for (const r of all) t = t + weighed(r);
  { const result = t; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (owned-again.kava, line 40)"); return result; }
}

// Read after a `break`: the last value made is read past the loop.
function broken(n) {
  const sums = []; if (!((Array.isArray(sums) && sums.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type sums: number[] failed (owned-again.kava, line 56)");
  let last = [0]; if (!((Array.isArray(last) && last.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type last: number[] failed (owned-again.kava, line 57)");
  for (let i = 0; i < 1000; i++) {
    last = [i, i * 3, i * 5];
    sums.push(weighed(last));
    if (i >= n) break;
  }
  { const result = weighed(sums) + weighed(last); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (owned-again.kava, line 55)"); return result; }
}

// `continue` past the read on some passes, the value read on later ones.
function skipping(n) {
  const sums = []; if (!((Array.isArray(sums) && sums.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type sums: number[] failed (owned-again.kava, line 68)");
  let held = [7]; if (!((Array.isArray(held) && held.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type held: number[] failed (owned-again.kava, line 69)");
  for (let i = 0; i < n; i++) {
    const a = [i, i + 4]; if (!((Array.isArray(a) && a.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type a: number[] failed (owned-again.kava, line 71)");
    if (i % 3 === 0) {
      held = a;
      continue;
    }
    sums.push(weighed(a) + weighed(held));
  }
  { const result = weighed(sums) + weighed(held); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (owned-again.kava, line 67)"); return result; }
}

// Nested loops: the inner site's last value is read by the outer loop.
function nested(n) {
  const sums = []; if (!((Array.isArray(sums) && sums.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type sums: number[] failed (owned-again.kava, line 83)");
  for (let i = 0; i < n; i++) {
    let inner = [0]; if (!((Array.isArray(inner) && inner.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type inner: number[] failed (owned-again.kava, line 85)");
    for (let j = 0; j < 5; j++) {
      inner = [i, j, i + j];
      sums.push(j);
    }
    sums.push(weighed(inner));
  }
  { const result = weighed(sums); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (owned-again.kava, line 82)"); return result; }
}

// Blocks of the sizes the frees hand back, made between the calls.
function churn(n) {
  const a = [n, n, n]; if (!((Array.isArray(a) && a.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type a: number[] failed (owned-again.kava, line 97)");
  const p = { left: n, right: n }; if (!(($kava_is_record(p, ["left", "right"]) && typeof p.left === "number" && typeof p.right === "number"))) $kava_fail("kava: type p: Pair failed (owned-again.kava, line 98)");
  { const result = $kava_item(a, (2), "`[]`", "owned-again.kava, line 99, column 11") + sumPair(p); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (owned-again.kava, line 96)"); return result; }
}

let total = 0; if (!(typeof total === "number")) $kava_fail("kava: type total: number failed (owned-again.kava, line 102)");
for (let i = 0; i < 40; i++) {
  total = total + chained(i) + gathered(i) + broken(i % 9) + skipping(i) + nested(i % 6) + churn(i);
}
console.log(chained(50), gathered(50), broken(20), skipping(50), nested(7));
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
