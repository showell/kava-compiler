// fibonacci_bignum.kava: benchmark_races/fib/fib_race.js in typed KavaScript, the fib race's compiled
// contestant (js-x86's kava mode): the same algorithm, limbs, loops and
// output, with types. A limb, a length, a count and a place are i64s, as
// fibonacci_bignum.roc's are U64s; a number is an i64[]. N is the full size's;
// a run gives its own as its argument, `fib_race N`, as the Roc twin takes
// it, so no compiler knows it before the run, and with none the run is the
// full size. benchmark_races/fib/README.md lists each change kava asked for.
//
// What follows is fib_race.js's own header.
//
// fib_race.js: compute F(N), the Nth Fibonacci number, and print it.
//
// The race is a fixed amount of work: each contestant computes the same
// F(N), and benchmark_races/run_fib_race.shale times each one's whole run from outside. N is
// chosen so that the compiled program takes about a minute on our box.
//
// The numbers outgrow a double after F(1476), so each one is an array of
// base-10^7 limbs, least significant first, and a step adds one into the
// other in place (no new arrays, so a program with no garbage collector
// can run it). A step costs time in proportion to the number's length, so
// the work grows as N squared.
//
// On the way the program holds its own arithmetic to F(100), computed
// offline with node's BigInt, and prints whether it matched; benchmark_races/run_fib_race.shale
// holds every line it prints to BigInt's (benchmark_races/fib/verify.js). It prints a
// short summary (F(100), F(1000)'s last digits, F(N)'s digit count and its
// first and last 20 digits), then the whole of F(N) in decimal, as its last
// line, built by digitsOf.
//
// The program is shaped for js-x86, the compiler in x86/, within the race's
// rules: the algorithm is the ordinary iterative one, and node runs this same
// source. The race's state lives in one function's own variables, not at
// the top level, since js-x86 keeps a top-level variable that functions
// capture in a cell, a value of unknown kind at every use, and a function's
// own variable in its frame with its kind known; addInto reads each length
// once, and takes the common part, where both numbers have a limb, in a loop
// of its own; the carry is chosen by a conditional of two numbers, which
// js-x86 makes with no jump, so the loop has no branch the limbs' values
// decide. benchmark_races/fib/README.md has what each choice measured.

const N = 740000; if (!($kava_is_i32(N))) $kava_fail("kava: type N: i32 failed (fibonacci_bignum.kava, line 41)"); // at least 1000
const BASE = 10000000; if (!($kava_is_i64(BASE))) $kava_fail("kava: type BASE: i64 failed (fibonacci_bignum.kava, line 42)"); // 10^7: a limb, and the sum of two limbs and a carry, stay exact

// a += b, in place; a and b are limb arrays, b at least as long as a and
// no longer than a + 1 (b is the larger number). The lengths are read once,
// and the common part, where both have a limb, is a loop of its own, apart
// from b's one limb past a's end and the carry's tail.
function addInto(a, b) {
  const aLength = a.length; if (!($kava_is_i64(aLength))) $kava_fail("kava: type aLength: i64 failed (fibonacci_bignum.kava, line 49)");
  const bLength = b.length; if (!($kava_is_i64(bLength))) $kava_fail("kava: type bLength: i64 failed (fibonacci_bignum.kava, line 50)");
  let carry = 0; if (!($kava_is_i64(carry))) $kava_fail("kava: type carry: i64 failed (fibonacci_bignum.kava, line 51)");
  let i = 0; if (!($kava_is_i64(i))) $kava_fail("kava: type i: i64 failed (fibonacci_bignum.kava, line 52)");
  while (i < aLength) {
    const s = $kava_i64($kava_i64($kava_item(a, (i), "`[]`", "fibonacci_bignum.kava, line 54, column 21") + $kava_item(b, (i), "`[]`", "fibonacci_bignum.kava, line 54, column 28"), "`+`", "fibonacci_bignum.kava, line 54, column 25") + carry, "`+`", "fibonacci_bignum.kava, line 54, column 32"); if (!($kava_is_i64(s))) $kava_fail("kava: type s: i64 failed (fibonacci_bignum.kava, line 54)");
    carry = s >= BASE ? 1 : 0;
    $kava_slot(a, (i), "`[]`", "fibonacci_bignum.kava, line 56, column 6").item = $kava_i64(s - $kava_i64(carry * BASE, "`*`", "fibonacci_bignum.kava, line 56, column 22"), "`-`", "fibonacci_bignum.kava, line 56, column 14");
    i = $kava_i64(i + 1, "`+`", "fibonacci_bignum.kava, line 57, column 11");
  }
  while (i < bLength) {
    const s = $kava_i64($kava_item(b, (i), "`[]`", "fibonacci_bignum.kava, line 60, column 21") + carry, "`+`", "fibonacci_bignum.kava, line 60, column 25"); if (!($kava_is_i64(s))) $kava_fail("kava: type s: i64 failed (fibonacci_bignum.kava, line 60)");
    carry = s >= BASE ? 1 : 0;
    a.push($kava_i64(s - $kava_i64(carry * BASE, "`*`", "fibonacci_bignum.kava, line 62, column 22"), "`-`", "fibonacci_bignum.kava, line 62, column 14"));
    i = $kava_i64(i + 1, "`+`", "fibonacci_bignum.kava, line 63, column 11");
  }
  if (carry > 0) a.push(carry);
}

// A limb as exactly 7 digits, zeros in front.
function seven(limb) {
  let s = "" + limb; if (!(typeof s === "string")) $kava_fail("kava: type s: string failed (fibonacci_bignum.kava, line 70)");
  while (s.length < 7) s = "0" + s;
  { const result = s; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (fibonacci_bignum.kava, line 69)"); return result; }
}

// The number's decimal digits: each limb's digits, top limb first, joined
// once at the end, so the work is linear in the number's length.
function digitsOf(limbs) {
  const parts = ["" + $kava_item(limbs, ($kava_i64(limbs.length - 1, "`-`", "fibonacci_bignum.kava, line 78, column 52")), "`[]`", "fibonacci_bignum.kava, line 78, column 38")]; if (!((Array.isArray(parts) && parts.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type parts: string[] failed (fibonacci_bignum.kava, line 78)");
  let i = $kava_i64(limbs.length - 2, "`-`", "fibonacci_bignum.kava, line 79, column 29"); if (!($kava_is_i64(i))) $kava_fail("kava: type i: i64 failed (fibonacci_bignum.kava, line 79)");
  while (i >= 0) {
    parts.push(seven($kava_item(limbs, (i), "`[]`", "fibonacci_bignum.kava, line 81, column 27")));
    i = $kava_i64(i - 1, "`-`", "fibonacci_bignum.kava, line 82, column 11");
  }
  { const result = parts.join(""); if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (fibonacci_bignum.kava, line 77)"); return result; }
}

function digitCount(limbs) {
  { const result = $kava_i64($kava_i64(($kava_i64(limbs.length - 1, "`-`", "fibonacci_bignum.kava, line 88, column 24")) * 7, "`*`", "fibonacci_bignum.kava, line 88, column 29") + ("" + $kava_item(limbs, ($kava_i64(limbs.length - 1, "`-`", "fibonacci_bignum.kava, line 88, column 60")), "`[]`", "fibonacci_bignum.kava, line 88, column 46")).length, "`+`", "fibonacci_bignum.kava, line 88, column 33"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (fibonacci_bignum.kava, line 87)"); return result; }
}

// k steps from lo = F(n - 1) and hi = F(n). A step adds the smaller into
// the larger's place, so the arrays swap roles every step: they take them
// two at a time, and after an odd k the caller swaps its names for them.
function steps(lo, hi, k) {
  let j = 0; if (!($kava_is_i64(j))) $kava_fail("kava: type j: i64 failed (fibonacci_bignum.kava, line 95)");
  while ($kava_i64(j + 1, "`+`", "fibonacci_bignum.kava, line 96, column 12") < k) {
    addInto(lo, hi); // lo = F(n - 1) + F(n) = F(n + 1)
    addInto(hi, lo); // hi = F(n) + F(n + 1) = F(n + 2)
    j = $kava_i64(j + 2, "`+`", "fibonacci_bignum.kava, line 99, column 11");
  }
  if (j < k) addInto(lo, hi);
}

// F(100), computed once offline (node's BigInt): the program holds its own
// arithmetic to it on the way.
const F100 = "354224848179261915075";

// N as given, read whole, as squares_race.kava reads its own: `toI32` traps
// on a fraction or NaN, and `| 0` is the ToInt32 js-x86 proves an integer from.
// Below every other const: js-x86 stops treating consts as constants after a statement that can run code.
const n = process.argv.length > 2 ? $kava_to_i32(Number($kava_item(process.argv, (2), "`[]`", "fibonacci_bignum.kava, line 111, column 67")), "fibonacci_bignum.kava, line 111, column 42") | 0 : N; if (!($kava_is_i64(n))) $kava_fail("kava: type n: i64 failed (fibonacci_bignum.kava, line 111)");

// The race, all in one function, so that its state is the function's own
// variables: js-x86 keeps a variable no function literal can capture in the
// frame, its kind known (lo and hi are arrays), where a top-level variable
// lives in a cell on the heap and is a value of unknown kind at each use.
function race(n) {
  let lo = [0]; if (!((Array.isArray(lo) && lo.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type lo: i64[] failed (fibonacci_bignum.kava, line 118)"); // F(0)
  let hi = [1]; if (!((Array.isArray(hi) && hi.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type hi: i64[] failed (fibonacci_bignum.kava, line 119)"); // F(1)
  steps(lo, hi, 99); // F(100)
  let t = lo; if (!((Array.isArray(t) && t.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type t: i64[] failed (fibonacci_bignum.kava, line 121)"); // 99 steps is odd: swap
  lo = hi;
  hi = t;
  const f100 = digitsOf(hi); if (!(typeof f100 === "string")) $kava_fail("kava: type f100: string failed (fibonacci_bignum.kava, line 124)");
  steps(lo, hi, 900); // F(1000), an even count: no swap
  const f1000 = digitsOf(hi); if (!(typeof f1000 === "string")) $kava_fail("kava: type f1000: string failed (fibonacci_bignum.kava, line 126)");
  const rest = $kava_i64(n - 1000, "`-`", "fibonacci_bignum.kava, line 127, column 23"); if (!($kava_is_i64(rest))) $kava_fail("kava: type rest: i64 failed (fibonacci_bignum.kava, line 127)");
  steps(lo, hi, rest); // F(N)
  if ($kava_rem_i64(rest , 2, "`%`", "fibonacci_bignum.kava, line 129, column 12") === 1) {
    t = lo;
    lo = hi;
    hi = t;
  }

  const digits = digitsOf(hi); if (!(typeof digits === "string")) $kava_fail("kava: type digits: string failed (fibonacci_bignum.kava, line 135)");
  console.log(f100 === F100 ? "F(100) is " + F100 + ", as expected" : "F(100) is " + f100 + ", not " + F100);
  console.log("F(1000) ends " + f1000.slice($kava_i64(f1000.length - 12, "`-`", "fibonacci_bignum.kava, line 137, column 58"), f1000.length));
  console.log("F(" + n + "): " + digitCount(hi) + " digits");
  console.log("first digits " + digits.slice(0, 20) + ", last digits " + digits.slice($kava_i64(digits.length - 20, "`-`", "fibonacci_bignum.kava, line 139, column 101"), digits.length));
  console.log(digits);
}

race(n);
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
