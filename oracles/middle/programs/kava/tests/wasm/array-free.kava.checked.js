// Growth that hands its old block back (wasm/roc/Arrays.roc and Objects.roc,
// Strings.roc's free lists): an array or an object whose items or entries
// moved to a bigger block frees the old one, and later blocks reuse it. Had a
// free been wrong, a later block would land on items still read, and a sum
// below would differ from node's.

// The sum of an array's items, each weighted by its place.
function weighed(a) {
  let t = 0; if (!(typeof t === "number")) $kava_fail("kava: type t: number failed (array-free.kava, line 9)");
  for (let i = 0; i < a.length; (i = $kava_i64(i + 1, "`++`", "array-free.kava, line 10, column 39"), i - 1)) t = t + $kava_item(a, (i), "`[]`", "array-free.kava, line 10, column 52") * ($kava_i64(i + 1, "`+`", "array-free.kava, line 10, column 69"));
  { const result = t; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (array-free.kava, line 8)"); return result; }
}

// Two arrays grown in turn, so each one's freed blocks are the other's to
// reuse, and a third made after both.
function interleaved(n) {
  const a = []; if (!((Array.isArray(a) && a.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type a: number[] failed (array-free.kava, line 17)");
  const b = []; if (!((Array.isArray(b) && b.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type b: number[] failed (array-free.kava, line 18)");
  for (let i = 0; i < n; i++) {
    a.push(i);
    b.push(n - i);
  }
  const c = []; if (!((Array.isArray(c) && c.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type c: number[] failed (array-free.kava, line 23)");
  for (let i = 0; i < n; i++) c.push(i * 3);
  { const result = weighed(a) + weighed(b) * 7 + weighed(c) * 11; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (array-free.kava, line 16)"); return result; }
}

// An array named by two variables, grown through each.
function aliased(n) {
  const a = []; if (!((Array.isArray(a) && a.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type a: number[] failed (array-free.kava, line 30)");
  const b = a; if (!((Array.isArray(b) && b.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type b: number[] failed (array-free.kava, line 31)");
  for (let i = 0; i < n; i++) a.push(i);
  for (let i = 0; i < n; i++) b.push(i * 2);
  const pad = []; if (!((Array.isArray(pad) && pad.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type pad: number[] failed (array-free.kava, line 34)");
  for (let i = 0; i < n; i++) pad.push(-1);
  { const result = weighed(a) + weighed(b) + (a.length) + (b.length) + (pad.length); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (array-free.kava, line 29)"); return result; }
}

// An array held inside an object and inside another array, grown after it
// was put there, then read through each holder.
function held(n) {
  const xs = []; if (!((Array.isArray(xs) && xs.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type xs: number[] failed (array-free.kava, line 42)");
  const box = { items: xs, count: 0 }; if (!(($kava_is_record(box, ["items", "count"]) && (Array.isArray(box.items) && box.items.every(($kava_item_1) => typeof $kava_item_1 === "number")) && typeof box.count === "number"))) $kava_fail("kava: type box: { items: number[], count: number } failed (array-free.kava, line 43)");
  const shelf = [xs]; if (!((Array.isArray(shelf) && shelf.every(($kava_item_1) => (Array.isArray($kava_item_1) && $kava_item_1.every(($kava_item_2) => typeof $kava_item_2 === "number")))))) $kava_fail("kava: type shelf: number[][] failed (array-free.kava, line 44)");
  for (let i = 0; i < n; i++) {
    box.items.push(i);
    box.count = box.count + 1;
  }
  const pad = []; if (!((Array.isArray(pad) && pad.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type pad: number[] failed (array-free.kava, line 49)");
  for (let i = 0; i < n; i++) pad.push(i + 1000);
  let t = weighed(box.items) + box.count + weighed(pad); if (!(typeof t === "number")) $kava_fail("kava: type t: number failed (array-free.kava, line 51)");
  for (const s of shelf) t = t + weighed(s);
  { const result = t; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (array-free.kava, line 41)"); return result; }
}

// An array a function grows for its caller, as its argument.
function grow(a, n) {
  for (let i = 0; i < n; i++) a.push(i * i);
  { const result = (a.length); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (array-free.kava, line 57)"); return result; }
}
function passed(n) {
  const a = [1]; if (!((Array.isArray(a) && a.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type a: number[] failed (array-free.kava, line 62)");
  const made = grow(a, n); if (!(typeof made === "number")) $kava_fail("kava: type made: number failed (array-free.kava, line 63)");
  const b = []; if (!((Array.isArray(b) && b.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type b: number[] failed (array-free.kava, line 64)");
  grow(b, n);
  { const result = weighed(a) + weighed(b) + made; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (array-free.kava, line 61)"); return result; }
}

// Booleans, a byte an item, and strings grown past many doublings.
function flags(n) {
  const on = []; if (!((Array.isArray(on) && on.every(($kava_item_1) => typeof $kava_item_1 === "boolean")))) $kava_fail("kava: type on: boolean[] failed (array-free.kava, line 71)");
  for (let i = 0; i < n; i++) on.push(i % 3 === 0);
  const words = []; if (!((Array.isArray(words) && words.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type words: string[] failed (array-free.kava, line 73)");
  for (let i = 0; i < n; i++) words.push("w" + i);
  let t = 0; if (!(typeof t === "number")) $kava_fail("kava: type t: number failed (array-free.kava, line 75)");
  for (const f of on) if (f) t = t + 1;
  for (const w of words) t = t + (w.length);
  { const result = t; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (array-free.kava, line 70)"); return result; }
}

// Arrays of 5 items: each grows once, out of the room inside its record,
// which is never freed; later arrays must not land on it.
function small(n) {
  const all = []; if (!((Array.isArray(all) && all.every(($kava_item_1) => (Array.isArray($kava_item_1) && $kava_item_1.every(($kava_item_2) => typeof $kava_item_2 === "number")))))) $kava_fail("kava: type all: number[][] failed (array-free.kava, line 84)");
  for (let i = 0; i < n; i++) {
    const a = [i, i, i, i]; if (!((Array.isArray(a) && a.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type a: number[] failed (array-free.kava, line 86)");
    a.push(i + 1);
    all.push(a);
  }
  let t = 0; if (!(typeof t === "number")) $kava_fail("kava: type t: number failed (array-free.kava, line 90)");
  for (const a of all) t = t + weighed(a);
  { const result = t; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (array-free.kava, line 83)"); return result; }
}

// Objects of 10 keys, made in a function: the entries grow past the 4 in
// the record, then past 8, which frees the 8's block.

function wide(i) {
  { const result = { k0: i, k1: i + 1, k2: i + 2, k3: i + 3, k4: i + 4, k5: i + 5, k6: i + 6, k7: i + 7, k8: i + 8, k9: i + 9 }; if (!(($kava_is_record(result, ["k0", "k1", "k2", "k3", "k4", "k5", "k6", "k7", "k8", "k9"]) && typeof result.k0 === "number" && typeof result.k1 === "number" && typeof result.k2 === "number" && typeof result.k3 === "number" && typeof result.k4 === "number" && typeof result.k5 === "number" && typeof result.k6 === "number" && typeof result.k7 === "number" && typeof result.k8 === "number" && typeof result.k9 === "number"))) $kava_fail("kava: type result: Wide failed (array-free.kava, line 98)"); return result; }
}
function objects(n) {
  const all = []; if (!((Array.isArray(all) && all.every(($kava_item_1) => ($kava_is_record($kava_item_1, ["k0", "k1", "k2", "k3", "k4", "k5", "k6", "k7", "k8", "k9"]) && typeof $kava_item_1.k0 === "number" && typeof $kava_item_1.k1 === "number" && typeof $kava_item_1.k2 === "number" && typeof $kava_item_1.k3 === "number" && typeof $kava_item_1.k4 === "number" && typeof $kava_item_1.k5 === "number" && typeof $kava_item_1.k6 === "number" && typeof $kava_item_1.k7 === "number" && typeof $kava_item_1.k8 === "number" && typeof $kava_item_1.k9 === "number"))))) $kava_fail("kava: type all: Wide[] failed (array-free.kava, line 102)");
  for (let i = 0; i < n; i++) all.push(wide(i));
  let t = 0; if (!(typeof t === "number")) $kava_fail("kava: type t: number failed (array-free.kava, line 104)");
  for (const o of all) t = t + o.k0 + o.k3 * 2 + o.k8 * 3 + o.k9 * 4;
  { const result = t; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (array-free.kava, line 101)"); return result; }
}

// A loop whose passes hand their heap back (wasm/roc/PassReset.roc), each
// pass growing an array that frees its blocks: the free lists drop them at
// each jump back, and blocks freed before the loop stay below its mark.
function passes(n) {
  const before = []; if (!((Array.isArray(before) && before.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type before: number[] failed (array-free.kava, line 113)");
  for (let i = 0; i < 300; i++) before.push(i);
  let t = 0; if (!(typeof t === "number")) $kava_fail("kava: type t: number failed (array-free.kava, line 115)");
  for (let i = 0; i < n; i++) {
    const a = []; if (!((Array.isArray(a) && a.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type a: number[] failed (array-free.kava, line 117)");
    for (let j = 0; j < 40 + (i % 7); j++) a.push(j + i);
    const b = []; if (!((Array.isArray(b) && b.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type b: number[] failed (array-free.kava, line 119)");
    for (let j = 0; j < 20; j++) b.push(j);
    t = t + weighed(a) + $kava_item(b, (19), "`[]`", "array-free.kava, line 121, column 27");
  }
  const after = []; if (!((Array.isArray(after) && after.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type after: number[] failed (array-free.kava, line 123)");
  for (let i = 0; i < 300; i++) after.push(i * 2);
  { const result = t + weighed(before) + weighed(after); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (array-free.kava, line 112)"); return result; }
}

console.log(interleaved(1000));
console.log(aliased(700));
console.log(held(500));
console.log(passed(300));
console.log(flags(2000));
console.log(small(200));
console.log(objects(100));
console.log(passes(500));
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
