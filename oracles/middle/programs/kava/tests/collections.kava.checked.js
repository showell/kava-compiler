// Arrays and records proved: a fresh literal fits its type, a store into a
// typed array is held to its item type, `for...of` gives the item type, a
// record's fields are read and written by their types, and an integer
// field's arithmetic traps as a typed name's does, ending the program.
function total(xs) {
  let sum = 0; if (!(typeof sum === "number")) $kava_fail("kava: type sum: number failed (collections.kava, line 6)");
  for (const x of xs) sum += x;
  { const result = sum; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (collections.kava, line 5)"); return result; }
}

function evens(n) {
  const out = []; if (!((Array.isArray(out) && out.every(($kava_item_1) => $kava_is_i32($kava_item_1))))) $kava_fail("kava: type out: i32[] failed (collections.kava, line 12)");
  for (let i = 0; i < n; i = $kava_i32(i + ( 2), "`+=`", "collections.kava, line 13, column 33")) out.push(i);
  { const result = out; if (!((Array.isArray(result) && result.every(($kava_item_1) => $kava_is_i32($kava_item_1))))) $kava_fail("kava: type result: i32[] failed (collections.kava, line 11)"); return result; }
}

function withdraw(account, amount) {
  { const result = { owner: account.owner, balance: $kava_i64(account.balance - amount, "`-`", "collections.kava, line 18, column 59") }; if (!(($kava_is_record(result, ["owner", "balance"]) && typeof result.owner === "string" && $kava_is_i64(result.balance)))) $kava_fail("kava: type result: { owner: string, balance: i64 } failed (collections.kava, line 17)"); return result; }
}

function deposit(account, amount) {
  account.balance = $kava_i64(account.balance + ( amount), "`+=`", "collections.kava, line 22, column 19");
}

function names(people) {
  const out = []; if (!((Array.isArray(out) && out.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type out: string[] failed (collections.kava, line 26)");
  for (const who of people) out.push(who.first + " " + who.last);
  { const result = out; if (!((Array.isArray(result) && result.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type result: string[] failed (collections.kava, line 25)"); return result; }
}

const xs = [1.5, 2, 3]; if (!((Array.isArray(xs) && xs.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type xs: number[] failed (collections.kava, line 31)");
xs.push(4);
$kava_slot(xs, (0), "`[]`", "collections.kava, line 33, column 3").item = 0.5;
console.log(total(xs), xs.length, xs.includes(2), xs.indexOf(3), xs.join("-"));
console.log(evens(9));
const account = { owner: "ada", balance: 100 }; if (!(($kava_is_record(account, ["owner", "balance"]) && typeof account.owner === "string" && $kava_is_i64(account.balance)))) $kava_fail("kava: type account: { owner: string, balance: i64 } failed (collections.kava, line 36)");
console.log(withdraw(account, 30));
deposit(account, 5);
console.log(account.balance);
console.log(names([{ first: "Ada", last: "Lovelace" }, { first: "Alan", last: "Turing" }]));
deposit(account, 9007199254740991);
console.log(account.balance);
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
