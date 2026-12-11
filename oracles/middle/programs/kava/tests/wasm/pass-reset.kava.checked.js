// Loops whose passes hand their heap back (wasm/roc/PassReset.roc), and
// loops that must not: had a reset been wrong, a later allocation would land
// on a block still read, and a number below would differ from node's.

// Each pass's array dies with it: reset, over many passes.
function safeSum(n) {
  let t = 0; if (!(typeof t === "number")) $kava_fail("kava: type t: number failed (pass-reset.kava, line 7)");
  for (let i = 0; i < n; i++) {
    const a = [i, i + 1, i + 2]; if (!((Array.isArray(a) && a.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type a: number[] failed (pass-reset.kava, line 9)");
    t = t + $kava_item(a, (0), "`[]`", "pass-reset.kava, line 10, column 14") + $kava_item(a, (2), "`[]`", "pass-reset.kava, line 10, column 21");
  }
  { const result = t; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (pass-reset.kava, line 6)"); return result; }
}

// A reference kept out of the pass, read after the loop, then more made:
// no reset, and both print as made.
function keptOut(n) {
  let last = [0, 0]; if (!((Array.isArray(last) && last.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type last: number[] failed (pass-reset.kava, line 18)");
  for (let i = 0; i < n; i++) {
    last = [i, i * 2];
    const junk = [i + 100, i + 200, i + 300]; if (!((Array.isArray(junk) && junk.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type junk: number[] failed (pass-reset.kava, line 21)");
    if ($kava_item(junk, (0), "`[]`", "pass-reset.kava, line 22, column 13") < 0) { const result = junk; if (!((Array.isArray(result) && result.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type result: number[] failed (pass-reset.kava, line 17)"); return result; }
  }
  const after = [7, 8, 9]; if (!((Array.isArray(after) && after.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type after: number[] failed (pass-reset.kava, line 24)");
  console.log($kava_item(last, (0), "`[]`", "pass-reset.kava, line 25, column 19"), $kava_item(last, (1), "`[]`", "pass-reset.kava, line 25, column 28"), $kava_item(after, (0), "`[]`", "pass-reset.kava, line 25, column 38"), $kava_item(after, (2), "`[]`", "pass-reset.kava, line 25, column 48"));
  { const result = last; if (!((Array.isArray(result) && result.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type result: number[] failed (pass-reset.kava, line 17)"); return result; }
}

// Each pass's array pushed onto an older array: no reset.
function outer(n) {
  const keep = []; if (!((Array.isArray(keep) && keep.every(($kava_item_1) => (Array.isArray($kava_item_1) && $kava_item_1.every(($kava_item_2) => typeof $kava_item_2 === "number")))))) $kava_fail("kava: type keep: number[][] failed (pass-reset.kava, line 31)");
  for (let i = 0; i < n; i++) {
    const a = [i, i + 1]; if (!((Array.isArray(a) && a.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type a: number[] failed (pass-reset.kava, line 33)");
    keep.push(a);
    const pad = [99, 98, 97]; if (!((Array.isArray(pad) && pad.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type pad: number[] failed (pass-reset.kava, line 35)");
    if ($kava_item(pad, (0), "`[]`", "pass-reset.kava, line 36, column 12") < 0) keep.push(pad);
  }
  let s = 0; if (!(typeof s === "number")) $kava_fail("kava: type s: number failed (pass-reset.kava, line 38)");
  for (const a of keep) s = s + $kava_item(a, (0), "`[]`", "pass-reset.kava, line 39, column 34") * 1000 + $kava_item(a, (1), "`[]`", "pass-reset.kava, line 39, column 48");
  { const result = s; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (pass-reset.kava, line 30)"); return result; }
}

// A `return` from inside the loop, with its pass's array.
function found(n) {
  for (let i = 0; i < n; i++) {
    const a = [i, i * i]; if (!((Array.isArray(a) && a.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type a: number[] failed (pass-reset.kava, line 46)");
    if (i === 3) { const result = a; if (!((Array.isArray(result) && result.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type result: number[] failed (pass-reset.kava, line 44)"); return result; }
    const pad = [1, 2, 3, 4]; if (!((Array.isArray(pad) && pad.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type pad: number[] failed (pass-reset.kava, line 48)");
    if ($kava_item(pad, (0), "`[]`", "pass-reset.kava, line 49, column 12") < 0) { const result = pad; if (!((Array.isArray(result) && result.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type result: number[] failed (pass-reset.kava, line 44)"); return result; }
  }
  { const result = [0, 0]; if (!((Array.isArray(result) && result.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type result: number[] failed (pass-reset.kava, line 44)"); return result; }
}

// Nested loops: the inner pass's blocks go, the outer pass's row stays.
function nested(n) {
  let t = 0; if (!(typeof t === "number")) $kava_fail("kava: type t: number failed (pass-reset.kava, line 56)");
  for (let i = 0; i < n; i++) {
    const row = [i, i + 1]; if (!((Array.isArray(row) && row.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type row: number[] failed (pass-reset.kava, line 58)");
    for (let j = 0; j < n; j++) {
      const cell = [j, $kava_item(row, (1), "`[]`", "pass-reset.kava, line 60, column 37")]; if (!((Array.isArray(cell) && cell.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type cell: number[] failed (pass-reset.kava, line 60)");
      t = t + $kava_item(cell, (0), "`[]`", "pass-reset.kava, line 61, column 19") * $kava_item(cell, (1), "`[]`", "pass-reset.kava, line 61, column 29");
    }
    t = t + $kava_item(row, (0), "`[]`", "pass-reset.kava, line 63, column 16");
  }
  { const result = t; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (pass-reset.kava, line 55)"); return result; }
}

// A function that keeps its argument: no reset around its calls.
const kept = [[0, 0]]; if (!((Array.isArray(kept) && kept.every(($kava_item_1) => (Array.isArray($kava_item_1) && $kava_item_1.every(($kava_item_2) => typeof $kava_item_2 === "number")))))) $kava_fail("kava: type kept: number[][] failed (pass-reset.kava, line 69)");
function keepIt(a) {
  kept.push(a);
  { const result = (a.length); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (pass-reset.kava, line 70)"); return result; }
}
function keeper(n) {
  let t = 0; if (!(typeof t === "number")) $kava_fail("kava: type t: number failed (pass-reset.kava, line 75)");
  for (let i = 0; i < n; i++) {
    t = t + keepIt([i, i + 10]);
    const pad = [5, 5, 5]; if (!((Array.isArray(pad) && pad.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type pad: number[] failed (pass-reset.kava, line 78)");
    t = t + $kava_item(pad, (0), "`[]`", "pass-reset.kava, line 79, column 16");
  }
  let s = 0; if (!(typeof s === "number")) $kava_fail("kava: type s: number failed (pass-reset.kava, line 81)");
  for (const a of kept) s = s + $kava_item(a, (1), "`[]`", "pass-reset.kava, line 82, column 34");
  { const result = t + s; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (pass-reset.kava, line 74)"); return result; }
}

// Strings: one built across passes (no reset), one made and dropped in
// each pass (reset).
function joined(n) {
  let s = ""; if (!(typeof s === "string")) $kava_fail("kava: type s: string failed (pass-reset.kava, line 89)");
  for (let i = 0; i < n; i++) {
    const w = "w" + i; if (!(typeof w === "string")) $kava_fail("kava: type w: string failed (pass-reset.kava, line 91)");
    s = s + w + ",";
  }
  { const result = s; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (pass-reset.kava, line 88)"); return result; }
}
function lengths(n) {
  let t = 0; if (!(typeof t === "number")) $kava_fail("kava: type t: number failed (pass-reset.kava, line 97)");
  for (let i = 0; i < n; i++) {
    const w = "item" + i; if (!(typeof w === "string")) $kava_fail("kava: type w: string failed (pass-reset.kava, line 99)");
    t = t + (w.length);
  }
  { const result = t; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (pass-reset.kava, line 96)"); return result; }
}

// A span loop the lowering tests once before it and lowers twice: both
// copies hand their pass's array back.
function spanSum(px, from, to) {
  let t = 0; if (!($kava_is_i32(t))) $kava_fail("kava: type t: i32 failed (pass-reset.kava, line 108)");
  for (let x = from; x < to; (x = $kava_i64(x + 1, "`++`", "pass-reset.kava, line 109, column 36"), x - 1)) {
    const pair = [$kava_item(px, (x), "`[]`", "pass-reset.kava, line 110, column 28"), 1]; if (!((Array.isArray(pair) && pair.every(($kava_item_1) => $kava_is_i32($kava_item_1))))) $kava_fail("kava: type pair: i32[] failed (pass-reset.kava, line 110)");
    t = $kava_i32($kava_i32(t + $kava_item(pair, (0), "`[]`", "pass-reset.kava, line 111, column 17"), "`+`", "pass-reset.kava, line 111, column 11") + $kava_item(pair, (1), "`[]`", "pass-reset.kava, line 111, column 27"), "`+`", "pass-reset.kava, line 111, column 21");
  }
  { const result = t; if (!($kava_is_i32(result))) $kava_fail("kava: type result: i32 failed (pass-reset.kava, line 107)"); return result; }
}

console.log(safeSum(20000));
const k = keptOut(500); if (!((Array.isArray(k) && k.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type k: number[] failed (pass-reset.kava, line 117)");
const k2 = [41, 42]; if (!((Array.isArray(k2) && k2.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type k2: number[] failed (pass-reset.kava, line 118)");
console.log($kava_item(k, (0), "`[]`", "pass-reset.kava, line 119, column 14"), $kava_item(k, (1), "`[]`", "pass-reset.kava, line 119, column 20"), $kava_item(k2, (1), "`[]`", "pass-reset.kava, line 119, column 27"));
console.log(outer(300));
const f = found(10); if (!((Array.isArray(f) && f.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type f: number[] failed (pass-reset.kava, line 121)");
const g = [5, 5, 5, 5]; if (!((Array.isArray(g) && g.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type g: number[] failed (pass-reset.kava, line 122)");
console.log($kava_item(f, (0), "`[]`", "pass-reset.kava, line 123, column 14"), $kava_item(f, (1), "`[]`", "pass-reset.kava, line 123, column 20"), $kava_item(g, (0), "`[]`", "pass-reset.kava, line 123, column 26"));
console.log(nested(40));
console.log(keeper(200));
console.log(joined(12));
console.log(lengths(1000));
const px = [3, 1, 4, 1, 5, 9, 2, 6]; if (!((Array.isArray(px) && px.every(($kava_item_1) => $kava_is_i32($kava_item_1))))) $kava_fail("kava: type px: i32[] failed (pass-reset.kava, line 128)");
console.log(spanSum(px, 0, 8), spanSum(px, 2, 5));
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
