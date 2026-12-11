// Strings of 2-, 3- and 4-byte UTF-8 (a 4-byte character is a surrogate
// pair, two UTF-16 units) through every string operation wasm compiles,
// with `.length` of each result: the units word a string's maker keeps.
const two = "é"; if (!(typeof two === "string")) $kava_fail("kava: type two: string failed (string-utf16.kava, line 4)");
const three = "日"; if (!(typeof three === "string")) $kava_fail("kava: type three: string failed (string-utf16.kava, line 5)");
const four = "😀"; if (!(typeof four === "string")) $kava_fail("kava: type four: string failed (string-utf16.kava, line 6)");
console.log(two, two.length, three, three.length, four, four.length);
console.log("ñandú", "ñandú".length, "Ελλάδα", "Ελλάδα".length);
console.log("𝄞𝄢", "𝄞𝄢".length, "a𐍈b", "a𐍈b".length);

// `+` of two strings, and of a string and a number either way round.
const mixed = two + three + four; if (!(typeof mixed === "string")) $kava_fail("kava: type mixed: string failed (string-utf16.kava, line 12)");
console.log(mixed, mixed.length, (four + four).length, (mixed + mixed).length);
console.log(four + 1.5, (four + 1.5).length, (-0.25 + three).length);
console.log(("" + four).length, (four + "").length, ("" + "").length);

// `+=` in a loop: each round adds a pair, a 3-byte and a 2-byte character.
function grown(rounds) {
  let s = ""; if (!(typeof s === "string")) $kava_fail("kava: type s: string failed (string-utf16.kava, line 19)");
  for (let i = 0; i < rounds; (i = $kava_i32(i + 1, "`++`", "string-utf16.kava, line 20, column 37"), i - 1)) {
    s += four;
    s += three + two;
  }
  { const result = s; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (string-utf16.kava, line 18)"); return result; }
}
console.log(grown(1), grown(1).length, grown(10).length, grown(100).length);

// Template literals of strings, numbers and booleans around the characters.
const n = 42; if (!($kava_is_i32(n))) $kava_fail("kava: type n: i32 failed (string-utf16.kava, line 29)");
const flag = true; if (!(typeof flag === "boolean")) $kava_fail("kava: type flag: boolean failed (string-utf16.kava, line 30)");
const t = `${four}=${n}${two}${flag}${three}`; if (!(typeof t === "string")) $kava_fail("kava: type t: string failed (string-utf16.kava, line 31)");
console.log(t, t.length);
console.log(`${t}${t}`.length, `${four}`.length, `é${four}日`.length);

// Comparisons and `switch` on texts holding the characters.
console.log(mixed === two + three + four, mixed !== mixed + "", four < "�");
console.log(four + "a" > four, two <= two + four, three >= two);
function kind(s) {
  switch (s) {
    case "é": { const result = "two"; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (string-utf16.kava, line 38)"); return result; }
    case "日": { const result = "three"; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (string-utf16.kava, line 38)"); return result; }
    case "😀": { const result = "four"; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (string-utf16.kava, line 38)"); return result; }
  }
  { const result = "other"; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (string-utf16.kava, line 38)"); return result; }
}
console.log(kind(two), kind(three), kind(four), kind(four + two), kind(four + two).length);

// Strings through calls and recursion keep their counts.
function wrapped(s, depth) {
  if (depth === 0) { const result = s; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (string-utf16.kava, line 49)"); return result; }
  { const result = wrapped("[" + s + four + "]", $kava_i32(depth - 1, "`-`", "string-utf16.kava, line 51, column 46")); if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (string-utf16.kava, line 49)"); return result; }
}
const w = wrapped(three, 5); if (!(typeof w === "string")) $kava_fail("kava: type w: string failed (string-utf16.kava, line 53)");
console.log(w, w.length);

// The tests: a string of only a pair is truthy, the empty string falsy.
if (four) console.log("a pair is truthy", four.length);
if (!(four + "").length) console.log("never");
console.log($kava_i64(("ab" + four + "cd").length + (two + three).length, "`+`", "string-utf16.kava, line 59, column 41"));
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
