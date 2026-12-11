// Walks counted with an integer place (CountedWalks' `counted_places`,
// js-to-wasm's integer slots): over an `i64[]`'s words, numbers, booleans
// and strings, nested, with `continue` and `break`, over an array pushed
// to while it is walked, and a walk followed by a fractional `let`, which
// a later scope may put in the walk's hidden slot.
function walks(n) {
  const ws = [5, -3, 9007199254740991, 0]; if (!((Array.isArray(ws) && ws.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type ws: i64[] failed (walks-counted.kava, line 7)");
  const ns = [0.5, -2.25, 3]; if (!((Array.isArray(ns) && ns.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type ns: number[] failed (walks-counted.kava, line 8)");
  const bs = [true, false, true]; if (!((Array.isArray(bs) && bs.every(($kava_item_1) => typeof $kava_item_1 === "boolean")))) $kava_fail("kava: type bs: boolean[] failed (walks-counted.kava, line 9)");
  const ss = ["a", "bc", ""]; if (!((Array.isArray(ss) && ss.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type ss: string[] failed (walks-counted.kava, line 10)");
  let w = 0; if (!($kava_is_i64(w))) $kava_fail("kava: type w: i64 failed (walks-counted.kava, line 11)");
  for (const x of ws) {
    if (x === 0) continue;
    w = $kava_i64(w + $kava_rem_i64(x , 1000, "`%`", "walks-counted.kava, line 14, column 15"), "`+`", "walks-counted.kava, line 14, column 11");
  }
  let f = 0; if (!(typeof f === "number")) $kava_fail("kava: type f: number failed (walks-counted.kava, line 16)");
  for (const x of ns) f = f + x;
  let t = 0; if (!($kava_is_i64(t))) $kava_fail("kava: type t: i64 failed (walks-counted.kava, line 18)");
  for (const b of bs) if (b) t = $kava_i64(t + 1, "`+`", "walks-counted.kava, line 19, column 36");
  let s = ""; if (!(typeof s === "string")) $kava_fail("kava: type s: string failed (walks-counted.kava, line 20)");
  for (const x of ss) s = s + x + "|";
  let pairs = 0; if (!($kava_is_i64(pairs))) $kava_fail("kava: type pairs: i64 failed (walks-counted.kava, line 22)");
  for (const a of ws) {
    for (const b of ws) {
      if (b === a) break;
      pairs = $kava_i64(pairs + 1, "`+`", "walks-counted.kava, line 26, column 21");
    }
  }
  const grow = [1, 2]; if (!((Array.isArray(grow) && grow.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type grow: i64[] failed (walks-counted.kava, line 29)");
  let seen = 0; if (!($kava_is_i64(seen))) $kava_fail("kava: type seen: i64 failed (walks-counted.kava, line 30)");
  for (const g of grow) {
    if (grow.length < n) grow.push($kava_i64(g + 10, "`+`", "walks-counted.kava, line 32, column 38"));
    seen = $kava_i64(seen + g, "`+`", "walks-counted.kava, line 33, column 17");
  }
  { const result = w + " " + f + " " + t + " " + s + " " + pairs + " " + seen + " " + grow.length; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (walks-counted.kava, line 6)"); return result; }
}
function after() {
  const xs = [1, 2, 3]; if (!((Array.isArray(xs) && xs.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type xs: i64[] failed (walks-counted.kava, line 38)");
  let sum = 0; if (!($kava_is_i64(sum))) $kava_fail("kava: type sum: i64 failed (walks-counted.kava, line 39)");
  for (const x of xs) sum = $kava_i64(sum + x, "`+`", "walks-counted.kava, line 40, column 33");
  let half = 0.5; if (!(typeof half === "number")) $kava_fail("kava: type half: number failed (walks-counted.kava, line 41)");
  for (let i = 0; i < sum; (i = $kava_i64(i + 1, "`++`", "walks-counted.kava, line 42, column 34"), i - 1)) half = half + 0.25;
  { const result = half; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (walks-counted.kava, line 37)"); return result; }
}
function main() {
  console.log(walks(6));
  console.log(after());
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
