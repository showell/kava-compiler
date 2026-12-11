// Ownership's free at a return (wasm/roc/LowerOwned.roc's rule O1): an object or
// an array literal whose values the escape facts prove never leave the call
// that made it, made in no loop, is freed at each `return`, its items' or
// entries' own block with it. Each function below pairs a value that escapes
// (kept) with a near miss that is freed. After each call, `churn` makes
// blocks of the freed sizes, so a free that was wrong would put them over a
// kept value, and a sum would differ from node's.





const kept = []; if (!((Array.isArray(kept) && kept.every(($kava_item_1) => (Array.isArray($kava_item_1) && $kava_item_1.every(($kava_item_2) => typeof $kava_item_2 === "number")))))) $kava_fail("kava: type kept: number[][] failed (owned-free.kava, line 13)");

// The sum of an array's items, each weighted by its place.
function weighed(a) {
  let t = 0; if (!(typeof t === "number")) $kava_fail("kava: type t: number failed (owned-free.kava, line 17)");
  for (let i = 0; i < a.length; (i = $kava_i64(i + 1, "`++`", "owned-free.kava, line 18, column 39"), i - 1)) t = t + $kava_item(a, (i), "`[]`", "owned-free.kava, line 18, column 52") * ($kava_i64(i + 1, "`+`", "owned-free.kava, line 18, column 69"));
  { const result = t; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (owned-free.kava, line 16)"); return result; }
}

// Blocks of the sizes the frees hand back: small and grown arrays, plain and
// grown objects.
function churn(n) {
  const a = [n, n, n]; if (!((Array.isArray(a) && a.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type a: number[] failed (owned-free.kava, line 25)");
  const b = []; if (!((Array.isArray(b) && b.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type b: number[] failed (owned-free.kava, line 26)");
  for (let i = 0; i < 40; i++) b.push(n + i);
  const p = { left: n, right: n }; if (!(($kava_is_record(p, ["left", "right"]) && typeof p.left === "number" && typeof p.right === "number"))) $kava_fail("kava: type p: Pair failed (owned-free.kava, line 28)");
  const w = { k0: n, k1: n, k2: n, k3: n, k4: n, k5: n, k6: n, k7: n, k8: n, k9: n }; if (!(($kava_is_record(w, ["k0", "k1", "k2", "k3", "k4", "k5", "k6", "k7", "k8", "k9"]) && typeof w.k0 === "number" && typeof w.k1 === "number" && typeof w.k2 === "number" && typeof w.k3 === "number" && typeof w.k4 === "number" && typeof w.k5 === "number" && typeof w.k6 === "number" && typeof w.k7 === "number" && typeof w.k8 === "number" && typeof w.k9 === "number"))) $kava_fail("kava: type w: Wide failed (owned-free.kava, line 29)");
  { const result = $kava_item(a, (0), "`[]`", "owned-free.kava, line 30, column 11") + weighed(b) + sumPair(p) + w.k9; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (owned-free.kava, line 24)"); return result; }
}

function sumPair(p) {
  { const result = p.left + p.right * 3; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (owned-free.kava, line 33)"); return result; }
}

// Escapes by return; the scratch array beside it is freed.
function made(n) {
  const scratch = [n, n + 1, n + 2]; if (!((Array.isArray(scratch) && scratch.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type scratch: number[] failed (owned-free.kava, line 39)");
  const out = [weighed(scratch), n]; if (!((Array.isArray(out) && out.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type out: number[] failed (owned-free.kava, line 40)");
  { const result = out; if (!((Array.isArray(result) && result.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type result: number[] failed (owned-free.kava, line 38)"); return result; }
}

// Returned on one branch only: it escapes on both, and the scratch is freed.
function maybe(n, flag) {
  const a = [n, n * 2]; if (!((Array.isArray(a) && a.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type a: number[] failed (owned-free.kava, line 46)");
  const scratch = [n * 5, n * 6]; if (!((Array.isArray(scratch) && scratch.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type scratch: number[] failed (owned-free.kava, line 47)");
  if (flag) { const result = a; if (!((Array.isArray(result) && result.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type result: number[] failed (owned-free.kava, line 45)"); return result; }
  { const result = [weighed(scratch)]; if (!((Array.isArray(result) && result.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type result: number[] failed (owned-free.kava, line 45)"); return result; }
}

// Stored into a parameter's field: escapes; the scratch object is freed.
function fill(box, n) {
  const xs = [n, n + 1, n + 2]; if (!((Array.isArray(xs) && xs.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type xs: number[] failed (owned-free.kava, line 54)");
  box.items = xs;
  const p = { left: n, right: n + 1 }; if (!(($kava_is_record(p, ["left", "right"]) && typeof p.left === "number" && typeof p.right === "number"))) $kava_fail("kava: type p: Pair failed (owned-free.kava, line 56)");
  box.count = box.count + 1;
  { const result = sumPair(p); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (owned-free.kava, line 53)"); return result; }
}

// Stored into an older array's item and pushed into an older array: both
// escape; the scratch is freed.
function shelve(shelf, n) {
  const one = [n]; if (!((Array.isArray(one) && one.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type one: number[] failed (owned-free.kava, line 64)");
  const two = [n, n]; if (!((Array.isArray(two) && two.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type two: number[] failed (owned-free.kava, line 65)");
  $kava_slot(shelf, (0), "`[]`", "owned-free.kava, line 66, column 8").item = one;
  shelf.push(two);
  const scratch = [n, n, n, n]; if (!((Array.isArray(scratch) && scratch.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type scratch: number[] failed (owned-free.kava, line 68)");
  { const result = weighed(scratch); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (owned-free.kava, line 63)"); return result; }
}

// A callee that keeps its argument (into a top-level array), and one that
// only reads it: the first literal escapes, the second is freed.
function keep(a) {
  kept.push(a);
  { const result = (a.length); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (owned-free.kava, line 74)"); return result; }
}
function look(a) {
  { const result = $kava_item(a, (0), "`[]`", "owned-free.kava, line 79, column 11") + $kava_item(a, (1), "`[]`", "owned-free.kava, line 79, column 18"); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (owned-free.kava, line 78)"); return result; }
}
function handed(n) {
  const a = [n, n + 7]; if (!((Array.isArray(a) && a.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type a: number[] failed (owned-free.kava, line 82)");
  const b = [n * 2, n + 9]; if (!((Array.isArray(b) && b.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type b: number[] failed (owned-free.kava, line 83)");
  { const result = keep(a) + look(b); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (owned-free.kava, line 81)"); return result; }
}

// A `return` and a `break` inside a loop, the literal made before it: freed
// at each `return`; the one made in the loop is left.
function early(n) {
  const a = [n, n * 2]; if (!((Array.isArray(a) && a.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type a: number[] failed (owned-free.kava, line 90)");
  let t = 0; if (!(typeof t === "number")) $kava_fail("kava: type t: number failed (owned-free.kava, line 91)");
  for (let i = 0; i < 100; i++) {
    const b = [i]; if (!((Array.isArray(b) && b.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type b: number[] failed (owned-free.kava, line 93)");
    t = t + $kava_item(b, (0), "`[]`", "owned-free.kava, line 94, column 14");
    if (i === n) { const result = $kava_item(a, (1), "`[]`", "owned-free.kava, line 95, column 26") + t; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (owned-free.kava, line 89)"); return result; }
    if (i > 50) break;
  }
  { const result = $kava_item(a, (0), "`[]`", "owned-free.kava, line 98, column 11") + t; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (owned-free.kava, line 89)"); return result; }
}

// Grown items and grown entries: each freed with its record.
function grown(n) {
  const a = []; if (!((Array.isArray(a) && a.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type a: number[] failed (owned-free.kava, line 103)");
  for (let i = 0; i < 100; i++) a.push(i + n);
  const w = { k0: n, k1: n + 1, k2: n + 2, k3: n + 3, k4: n + 4, k5: n + 5, k6: n + 6, k7: n + 7, k8: n + 8, k9: n + 9 }; if (!(($kava_is_record(w, ["k0", "k1", "k2", "k3", "k4", "k5", "k6", "k7", "k8", "k9"]) && typeof w.k0 === "number" && typeof w.k1 === "number" && typeof w.k2 === "number" && typeof w.k3 === "number" && typeof w.k4 === "number" && typeof w.k5 === "number" && typeof w.k6 === "number" && typeof w.k7 === "number" && typeof w.k8 === "number" && typeof w.k9 === "number"))) $kava_fail("kava: type w: Wide failed (owned-free.kava, line 105)");
  { const result = weighed(a) + w.k0 + w.k9 + (a.length); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (owned-free.kava, line 102)"); return result; }
}

// Merged at a join with a parameter, then only read: a read hands it to
// nothing (Escapes.roc's `merged`), so it is freed at the return. The same
// join returned, or pushed into an older array, escapes for that reason.
function chosen(n, c, p) {
  const o = c ? { left: n, right: n + 1 } : p; if (!(($kava_is_record(o, ["left", "right"]) && typeof o.left === "number" && typeof o.right === "number"))) $kava_fail("kava: type o: Pair failed (owned-free.kava, line 113)");
  { const result = sumPair(o) + o.left; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (owned-free.kava, line 112)"); return result; }
}
function chosenOut(n, c, p) {
  const o = c ? { left: n, right: n + 2 } : p; if (!(($kava_is_record(o, ["left", "right"]) && typeof o.left === "number" && typeof o.right === "number"))) $kava_fail("kava: type o: Pair failed (owned-free.kava, line 117)");
  { const result = o; if (!(($kava_is_record(result, ["left", "right"]) && typeof result.left === "number" && typeof result.right === "number"))) $kava_fail("kava: type result: Pair failed (owned-free.kava, line 116)"); return result; }
}
function chosenStored(n, c, p, shelf) {
  const o = c ? { left: n, right: n + 3 } : p; if (!(($kava_is_record(o, ["left", "right"]) && typeof o.left === "number" && typeof o.right === "number"))) $kava_fail("kava: type o: Pair failed (owned-free.kava, line 121)");
  shelf.push(o);
  { const result = o.left; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (owned-free.kava, line 120)"); return result; }
}

// A recursion: each call's literal freed at its own return, below the
// caller's, which is still read after.
function depth(n) {
  const a = [n, n + 1, n + 2]; if (!((Array.isArray(a) && a.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type a: number[] failed (owned-free.kava, line 129)");
  if (n <= 0) { const result = $kava_item(a, (2), "`[]`", "owned-free.kava, line 130, column 23"); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (owned-free.kava, line 128)"); return result; }
  const below = depth(n - 1); if (!(typeof below === "number")) $kava_fail("kava: type below: number failed (owned-free.kava, line 131)");
  const b = [below, n]; if (!((Array.isArray(b) && b.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type b: number[] failed (owned-free.kava, line 132)");
  { const result = $kava_item(a, (0), "`[]`", "owned-free.kava, line 133, column 11") + $kava_item(a, (1), "`[]`", "owned-free.kava, line 133, column 18") + $kava_item(a, (2), "`[]`", "owned-free.kava, line 133, column 25") + $kava_item(b, (0), "`[]`", "owned-free.kava, line 133, column 32") + $kava_item(b, (1), "`[]`", "owned-free.kava, line 133, column 39"); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (owned-free.kava, line 128)"); return result; }
}

let total = 0; if (!(typeof total === "number")) $kava_fail("kava: type total: number failed (owned-free.kava, line 136)");
const outs = []; if (!((Array.isArray(outs) && outs.every(($kava_item_1) => (Array.isArray($kava_item_1) && $kava_item_1.every(($kava_item_2) => typeof $kava_item_2 === "number")))))) $kava_fail("kava: type outs: number[][] failed (owned-free.kava, line 137)");
for (let i = 0; i < 200; i++) {
  outs.push(made(i));
  total = total + churn(i);
}
let check = 0; if (!(typeof check === "number")) $kava_fail("kava: type check: number failed (owned-free.kava, line 142)");
for (const o of outs) check = check + weighed(o);
console.log(check, total);

const flagged = []; if (!((Array.isArray(flagged) && flagged.every(($kava_item_1) => (Array.isArray($kava_item_1) && $kava_item_1.every(($kava_item_2) => typeof $kava_item_2 === "number")))))) $kava_fail("kava: type flagged: number[][] failed (owned-free.kava, line 146)");
for (let i = 0; i < 100; i++) {
  flagged.push(maybe(i, i % 2 === 0));
  total = total + churn(i);
}
check = 0;
for (const o of flagged) check = check + weighed(o);
console.log(check);

const boxes = []; if (!((Array.isArray(boxes) && boxes.every(($kava_item_1) => ($kava_is_record($kava_item_1, ["items", "count"]) && (Array.isArray($kava_item_1.items) && $kava_item_1.items.every(($kava_item_2) => typeof $kava_item_2 === "number")) && typeof $kava_item_1.count === "number"))))) $kava_fail("kava: type boxes: Box[] failed (owned-free.kava, line 155)");
for (let i = 0; i < 100; i++) {
  const box = { items: [], count: 0 }; if (!(($kava_is_record(box, ["items", "count"]) && (Array.isArray(box.items) && box.items.every(($kava_item_1) => typeof $kava_item_1 === "number")) && typeof box.count === "number"))) $kava_fail("kava: type box: Box failed (owned-free.kava, line 157)");
  check = check + fill(box, i);
  boxes.push(box);
  total = total + churn(i);
}
for (const b of boxes) check = check + weighed(b.items) + b.count;
console.log(check);

const shelf = [[0]]; if (!((Array.isArray(shelf) && shelf.every(($kava_item_1) => (Array.isArray($kava_item_1) && $kava_item_1.every(($kava_item_2) => typeof $kava_item_2 === "number")))))) $kava_fail("kava: type shelf: number[][] failed (owned-free.kava, line 165)");
check = 0;
for (let i = 0; i < 100; i++) {
  check = check + shelve(shelf, i);
  total = total + churn(i);
}
for (const s of shelf) check = check + weighed(s);
console.log(check);

check = 0;
for (let i = 0; i < 100; i++) {
  check = check + handed(i);
  total = total + churn(i);
}
for (const k of kept) check = check + weighed(k);
console.log(check);

check = 0;
for (let i = 0; i < 120; i++) {
  check = check + early(i % 70);
  total = total + churn(i);
}
console.log(check);

check = 0;
for (let i = 0; i < 100; i++) {
  check = check + grown(i);
  total = total + churn(i);
}
console.log(check);

check = 0;
for (let i = 0; i < 30; i++) {
  check = check + depth(i);
  total = total + churn(i);
}
console.log(check, total);

const base = { left: 1, right: 2 }; if (!(($kava_is_record(base, ["left", "right"]) && typeof base.left === "number" && typeof base.right === "number"))) $kava_fail("kava: type base: Pair failed (owned-free.kava, line 203)");
const pairs = []; if (!((Array.isArray(pairs) && pairs.every(($kava_item_1) => ($kava_is_record($kava_item_1, ["left", "right"]) && typeof $kava_item_1.left === "number" && typeof $kava_item_1.right === "number"))))) $kava_fail("kava: type pairs: Pair[] failed (owned-free.kava, line 204)");
check = 0;
for (let i = 0; i < 100; i++) {
  check = check + chosen(i, i % 2 === 0, base);
  pairs.push(chosenOut(i, i % 3 === 0, base));
  check = check + chosenStored(i, i % 2 === 1, base, pairs);
  total = total + churn(i);
}
for (const q of pairs) check = check + sumPair(q);
console.log(check, total);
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
