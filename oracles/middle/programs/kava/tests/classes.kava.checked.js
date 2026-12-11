// Classes typed: declared fields, `this` typed in methods, `new` giving the
// class (a subclass's instance fits its parent's place), methods called on
// a known receiver held to their parameters, and an integer field's trap,
// which ends the program.
class Account {
  owner = "";
  balance = 0;
  constructor(owner, balance) { if (!(typeof owner === "string")) $kava_fail("kava: type owner: string failed (classes.kava, line 8)"); if (!($kava_is_i64(balance))) $kava_fail("kava: type balance: i64 failed (classes.kava, line 8)");
    this.owner = owner;
    this.balance = balance;
  }
  deposit(amount) { if (!($kava_is_i64(amount))) $kava_fail("kava: type amount: i64 failed (classes.kava, line 12)");
    this.balance = $kava_i64(this.balance + ( amount), "`+=`", "classes.kava, line 13, column 18");
    { const result = this.balance; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (classes.kava, line 12)"); return result; }
  }
  describe() {
    { const result = this.owner + " has " + this.balance; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (classes.kava, line 16)"); return result; }
  }
}

class Savings extends Account {
  rate = 0.5;
  constructor(owner, balance) { if (!(typeof owner === "string")) $kava_fail("kava: type owner: string failed (classes.kava, line 23)"); if (!($kava_is_i64(balance))) $kava_fail("kava: type balance: i64 failed (classes.kava, line 23)");
    super(owner, balance);
  }
  interest() {
    { const result = (this.balance) * this.rate; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (classes.kava, line 26)"); return result; }
  }
}

function total(accounts) {
  let sum = 0; if (!($kava_is_i64(sum))) $kava_fail("kava: type sum: i64 failed (classes.kava, line 32)");
  for (const account of accounts) sum = $kava_i64(sum + ( account.balance), "`+=`", "classes.kava, line 33, column 39");
  { const result = sum; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (classes.kava, line 31)"); return result; }
}

const ada = new Account("ada", 100); if (!(ada instanceof Account)) $kava_fail("kava: type ada: Account failed (classes.kava, line 37)");
const bob = new Savings("bob", 40); if (!(bob instanceof Savings)) $kava_fail("kava: type bob: Savings failed (classes.kava, line 38)");
ada.deposit(5);
console.log(ada.describe(), bob.describe(), bob.interest());
const all = [ada, bob]; if (!((Array.isArray(all) && all.every(($kava_item_1) => $kava_item_1 instanceof Account)))) $kava_fail("kava: type all: Account[] failed (classes.kava, line 41)");
console.log(total(all));
console.log(ada.deposit(9007199254740991));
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
