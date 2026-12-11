// nibble_machine.kava: benchmark_races/nibble/nibble.js in typed KavaScript, the Nibble race's compiled contestant
// (js-x86's kava mode). The same machine, loops and output as nibble.js,
// with types: every number is an i64, as nibble_machine.roc's are U64s. The one
// change kava asked for, `Math.floor(a / b)` written `divTrunc(a, b)` (Roc's
// `//`), is in benchmark_races/nibble/README.md with its refusal.
//
// ROUNDS is the full size's; a run gives its own as its argument, `nibble
// ROUNDS`, as nibble_machine.roc takes it, so no compiler knows it before the run.
// With none, the run is the full size. It is read whole, as squares'
// squares_race.kava reads its own: `toI32` traps on a fraction or NaN, and `| 0` is
// the ToInt32 js-x86 proves an integer from.

const ROUNDS = 21000; if (!($kava_is_i32(ROUNDS))) $kava_fail("kava: type ROUNDS: i32 failed (nibble_machine.kava, line 13)"); // about a minute compiled
const ACCEPTED = 4; if (!($kava_is_i64(ACCEPTED))) $kava_fail("kava: type ACCEPTED: i64 failed (nibble_machine.kava, line 14)");
const REJECTED = 5; if (!($kava_is_i64(REJECTED))) $kava_fail("kava: type REJECTED: i64 failed (nibble_machine.kava, line 15)");
const POINTS = 16384; if (!($kava_is_i64(POINTS))) $kava_fail("kava: type POINTS: i64 failed (nibble_machine.kava, line 16)");
const WANT = 5596; if (!($kava_is_i64(WANT))) $kava_fail("kava: type WANT: i64 failed (nibble_machine.kava, line 17)");
// Below every other const: js-x86 stops treating consts as constants after a statement that can run code.
const rounds = process.argv.length > 2 ? $kava_to_i32(Number($kava_item(process.argv, (2), "`[]`", "nibble_machine.kava, line 19, column 72")), "nibble_machine.kava, line 19, column 47") | 0 : ROUNDS; if (!($kava_is_i64(rounds))) $kava_fail("kava: type rounds: i64 failed (nibble_machine.kava, line 19)");

// One line: zero accepts at 0, decr rejects at 0 or takes 1 from AX, mod2
// keeps AX's low bit, nada does nothing. A run that is done stays done.
function step(run, op) {
  if (run > 3) { const result = run; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (nibble_machine.kava, line 23)"); return result; }
  if (op === 1 && run === 0) { const result = ACCEPTED; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (nibble_machine.kava, line 23)"); return result; }
  if (op === 2 && run === 0) { const result = REJECTED; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (nibble_machine.kava, line 23)"); return result; }
  if (op === 2) { const result = $kava_i64(run - 1, "`-`", "nibble_machine.kava, line 27, column 28"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (nibble_machine.kava, line 23)"); return result; }
  if (op === 3) { const result = $kava_rem_i64(run , 2, "`%`", "nibble_machine.kava, line 28, column 28"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (nibble_machine.kava, line 23)"); return result; }
  { const result = run; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (nibble_machine.kava, line 23)"); return result; }
}

// f itself: true when the program accepts the input. A run that gets past
// line 6 still going rejects. `places` is each line's place, line 1 first:
// 4^5, 4^4, ... 4^0.
function f(bits, places) {
  const input = $kava_div_i64(bits, 4096, "`divTrunc`", "nibble_machine.kava, line 36, column 22"); if (!($kava_is_i64(input))) $kava_fail("kava: type input: i64 failed (nibble_machine.kava, line 36)");
  const program = $kava_rem_i64(bits , 4096, "`%`", "nibble_machine.kava, line 37, column 29"); if (!($kava_is_i64(program))) $kava_fail("kava: type program: i64 failed (nibble_machine.kava, line 37)");
  let run = input; if (!($kava_is_i64(run))) $kava_fail("kava: type run: i64 failed (nibble_machine.kava, line 38)");
  for (const place of places) run = step(run, $kava_rem_i64($kava_div_i64(program, place, "`divTrunc`", "nibble_machine.kava, line 39, column 47") , 4, "`%`", "nibble_machine.kava, line 39, column 72"));
  { const result = run === ACCEPTED; if (!(typeof result === "boolean")) $kava_fail("kava: type result: boolean failed (nibble_machine.kava, line 35)"); return result; }
}

function main(rounds) {
  const places = [1024, 256, 64, 16, 4, 1]; if (!((Array.isArray(places) && places.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type places: i64[] failed (nibble_machine.kava, line 44)");
  let total = 0; if (!($kava_is_i64(total))) $kava_fail("kava: type total: i64 failed (nibble_machine.kava, line 45)");
  let wrong = 0; if (!($kava_is_i64(wrong))) $kava_fail("kava: type wrong: i64 failed (nibble_machine.kava, line 46)");
  let first = 0; if (!($kava_is_i64(first))) $kava_fail("kava: type first: i64 failed (nibble_machine.kava, line 47)");
  for (let r = 0; r < rounds; (r = $kava_i64(r + 1, "`++`", "nibble_machine.kava, line 48, column 37"), r - 1)) {
    let count = 0; if (!($kava_is_i64(count))) $kava_fail("kava: type count: i64 failed (nibble_machine.kava, line 49)");
    for (let bits = 0; bits < POINTS; (bits = $kava_i64(bits + 1, "`++`", "nibble_machine.kava, line 50, column 48"), bits - 1)) {
      if (f(bits, places)) count = $kava_i64(count + 1, "`+`", "nibble_machine.kava, line 51, column 42");
    }
    if (r === 0) first = count;
    if (count !== WANT) wrong = $kava_i64(wrong + 1, "`+`", "nibble_machine.kava, line 54, column 39");
    total = $kava_i64(total + count, "`+`", "nibble_machine.kava, line 55, column 19");
  }
  console.log("f is 1 at " + first + " of " + POINTS + " points");
  console.log(rounds + " rounds, " + total + " points where f is 1 in all");
  console.log(wrong === 0 ? "PASS" : "FAIL: " + wrong + " rounds counted another number");
}

main(rounds);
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
