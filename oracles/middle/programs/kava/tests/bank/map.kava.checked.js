// map.kava: the bank race with the original's dictionary, a typed
// `Map<string, Account>` keyed by the account's name (idiom e,
// kava/bank.shale), its names in an array beside it as the original keeps
// them. A transfer looks both accounts up by name, `accounts.get(name)`,
// and changes them where the Map holds them; nothing is owned, as in
// shared.kava. The audit walks the Map's keys as the original walks
// Object.keys.

const TRANSFERS = 110000000; if (!($kava_is_i64(TRANSFERS))) $kava_fail("kava: type TRANSFERS: i64 failed (map.kava, line 9)");
const COUNT = 500; if (!($kava_is_i64(COUNT))) $kava_fail("kava: type COUNT: i64 failed (map.kava, line 10)");
const SEED = 20261126; if (!($kava_is_i64(SEED))) $kava_fail("kava: type SEED: i64 failed (map.kava, line 11)");
const MULTIPLIER = 48271; if (!($kava_is_i64(MULTIPLIER))) $kava_fail("kava: type MULTIPLIER: i64 failed (map.kava, line 12)");
const MODULUS = 2147483647; if (!($kava_is_i64(MODULUS))) $kava_fail("kava: type MODULUS: i64 failed (map.kava, line 13)");
const MAX_AMOUNT = 50000; if (!($kava_is_i64(MAX_AMOUNT))) $kava_fail("kava: type MAX_AMOUNT: i64 failed (map.kava, line 14)");
const AUDIT_EVERY = 10000; if (!($kava_is_i64(AUDIT_EVERY))) $kava_fail("kava: type AUDIT_EVERY: i64 failed (map.kava, line 15)");
const CHECK_AT = 100000; if (!($kava_is_i64(CHECK_AT))) $kava_fail("kava: type CHECK_AT: i64 failed (map.kava, line 16)");
const CHECKSUM_AT = 401234543; if (!($kava_is_i64(CHECKSUM_AT))) $kava_fail("kava: type CHECKSUM_AT: i64 failed (map.kava, line 17)");
const PRIME = 1000000007; if (!($kava_is_i64(PRIME))) $kava_fail("kava: type PRIME: i64 failed (map.kava, line 18)");

class Account {
  name = "";
  balance = 0;
  deposits = 0;
  withdrawals = 0;
  declined = 0;

  constructor(name, balance) { if (!(typeof name === "string")) $kava_fail("kava: type name: string failed (map.kava, line 27)"); if (!($kava_is_i64(balance))) $kava_fail("kava: type balance: i64 failed (map.kava, line 27)");
    this.name = name;
    this.balance = balance;
  }

  deposit(amount) { if (!($kava_is_i64(amount))) $kava_fail("kava: type amount: i64 failed (map.kava, line 32)");
    this.balance = $kava_i64(this.balance + ( amount), "`+=`", "map.kava, line 33, column 18");
    this.deposits = $kava_i64(this.deposits + ( 1), "`+=`", "map.kava, line 34, column 19");
  }

  // Whether the money left: false, and a decline counted, when the balance
  // is short.
  withdraw(amount) { if (!($kava_is_i64(amount))) $kava_fail("kava: type amount: i64 failed (map.kava, line 39)");
    if (amount > this.balance) {
      this.declined = $kava_i64(this.declined + ( 1), "`+=`", "map.kava, line 41, column 21");
      { const result = false; if (!(typeof result === "boolean")) $kava_fail("kava: type result: boolean failed (map.kava, line 39)"); return result; }
    }
    this.balance = $kava_i64(this.balance - ( amount), "`-=`", "map.kava, line 44, column 18");
    this.withdrawals = $kava_i64(this.withdrawals + ( 1), "`+=`", "map.kava, line 45, column 22");
    { const result = true; if (!(typeof result === "boolean")) $kava_fail("kava: type result: boolean failed (map.kava, line 39)"); return result; }
  }
}

class Random {
  seed = 0;

  constructor(seed) { if (!($kava_is_i64(seed))) $kava_fail("kava: type seed: i64 failed (map.kava, line 53)");
    this.seed = seed;
  }

  next() {
    this.seed = $kava_rem_i64(($kava_i64(this.seed * MULTIPLIER, "`*`", "map.kava, line 58, column 28")) , MODULUS, "`%`", "map.kava, line 58, column 42");
    { const result = this.seed; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (map.kava, line 57)"); return result; }
  }
}



function opening(i) {
  { const result = $kava_i64(10000 + $kava_rem_i64(($kava_i64(i * 7919, "`*`", "map.kava, line 66, column 21")) , 90000, "`%`", "map.kava, line 66, column 29"), "`+`", "map.kava, line 66, column 16"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (map.kava, line 65)"); return result; }
}

function audit(accounts) {
  let total = 0; if (!($kava_is_i64(total))) $kava_fail("kava: type total: i64 failed (map.kava, line 70)");
  for (const name of accounts.keys()) total = $kava_i64(total + ( $kava_held(accounts.get(name), "`get`", "map.kava, line 71, column 57").balance), "`+=`", "map.kava, line 71, column 45");
  { const result = total; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (map.kava, line 69)"); return result; }
}

function checksum(accounts, names) {
  let h = 0; if (!($kava_is_i64(h))) $kava_fail("kava: type h: i64 failed (map.kava, line 76)");
  for (const name of names) {
    const account = $kava_held(accounts.get(name), "`get`", "map.kava, line 78, column 39"); if (!(account instanceof Account)) $kava_fail("kava: type account: Account failed (map.kava, line 78)");
    h = $kava_rem_i64(($kava_i64($kava_i64(h * 31, "`*`", "map.kava, line 79, column 12") + account.balance, "`+`", "map.kava, line 79, column 17")) , PRIME, "`%`", "map.kava, line 79, column 36");
    h = $kava_rem_i64(($kava_i64($kava_i64(h * 31, "`*`", "map.kava, line 80, column 12") + account.deposits, "`+`", "map.kava, line 80, column 17")) , PRIME, "`%`", "map.kava, line 80, column 37");
    h = $kava_rem_i64(($kava_i64($kava_i64(h * 31, "`*`", "map.kava, line 81, column 12") + account.withdrawals, "`+`", "map.kava, line 81, column 17")) , PRIME, "`%`", "map.kava, line 81, column 40");
    h = $kava_rem_i64(($kava_i64($kava_i64(h * 31, "`*`", "map.kava, line 82, column 12") + account.declined, "`+`", "map.kava, line 82, column 17")) , PRIME, "`%`", "map.kava, line 82, column 37");
  }
  { const result = h; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (map.kava, line 75)"); return result; }
}

function transfers(accounts, names, ledger, random, from, to) {
  let step = from; if (!($kava_is_i64(step))) $kava_fail("kava: type step: i64 failed (map.kava, line 88)");
  while (step < to) {
    const payer = $kava_held(accounts.get($kava_item(names, ($kava_rem_i64(random.next() , COUNT, "`%`", "map.kava, line 90, column 61")), "`[]`", "map.kava, line 90, column 46")), "`get`", "map.kava, line 90, column 37"); if (!(payer instanceof Account)) $kava_fail("kava: type payer: Account failed (map.kava, line 90)");
    const payee = $kava_held(accounts.get($kava_item(names, ($kava_rem_i64(random.next() , COUNT, "`%`", "map.kava, line 91, column 61")), "`[]`", "map.kava, line 91, column 46")), "`get`", "map.kava, line 91, column 37"); if (!(payee instanceof Account)) $kava_fail("kava: type payee: Account failed (map.kava, line 91)");
    const amount = $kava_i64($kava_rem_i64(random.next() , MAX_AMOUNT, "`%`", "map.kava, line 92, column 39") + 1, "`+`", "map.kava, line 92, column 52"); if (!($kava_is_i64(amount))) $kava_fail("kava: type amount: i64 failed (map.kava, line 92)");
    if (payer !== payee && payer.withdraw(amount)) payee.deposit(amount);
    step = $kava_i64(step + 1, "`+`", "map.kava, line 94, column 17");
    if ($kava_rem_i64(step , AUDIT_EVERY, "`%`", "map.kava, line 95, column 14") === 0) {
      ledger.audits = $kava_i64(ledger.audits + ( 1), "`+=`", "map.kava, line 96, column 21");
      if (audit(accounts) !== ledger.total) ledger.unbalanced = $kava_i64(ledger.unbalanced + ( 1), "`+=`", "map.kava, line 97, column 63");
    }
  }
}

function race() {
  const names = []; if (!((Array.isArray(names) && names.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type names: string[] failed (map.kava, line 103)");
  const accounts = new Map(); if (!((accounts instanceof Map && Array.from(accounts).every(([$kava_key_1, $kava_value_1]) => typeof $kava_key_1 === "string" && $kava_value_1 instanceof Account)))) $kava_fail("kava: type accounts: Map<string, Account> failed (map.kava, line 104)");
  let i = 0; if (!($kava_is_i64(i))) $kava_fail("kava: type i: i64 failed (map.kava, line 105)");
  while (i < COUNT) {
    const name = "acct-" + i; if (!(typeof name === "string")) $kava_fail("kava: type name: string failed (map.kava, line 107)");
    names.push(name);
    accounts.set(name, new Account(name, $kava_edge_opening(opening)(i)));
    i = $kava_i64(i + 1, "`+`", "map.kava, line 110, column 11");
  }
  const ledger = { total: $kava_edge_audit(audit)(accounts), audits: 0, unbalanced: 0 }; if (!(($kava_is_record(ledger, ["total", "audits", "unbalanced"]) && $kava_is_i64(ledger.total) && $kava_is_i64(ledger.audits) && $kava_is_i64(ledger.unbalanced)))) $kava_fail("kava: type ledger: Ledger failed (map.kava, line 112)");
  const random = new Random(SEED); if (!(random instanceof Random)) $kava_fail("kava: type random: Random failed (map.kava, line 113)");
  $kava_edge_transfers(transfers)(accounts, names, ledger, random, 0, CHECK_AT);
  const early = $kava_edge_checksum(checksum)(accounts, names); if (!($kava_is_i64(early))) $kava_fail("kava: type early: i64 failed (map.kava, line 115)");
  $kava_edge_transfers(transfers)(accounts, names, ledger, random, CHECK_AT, TRANSFERS);

  console.log(early === CHECKSUM_AT ? "checksum after " + CHECK_AT + " transfers " + early + ", as expected" : "checksum after " + CHECK_AT + " transfers " + early + ", not " + CHECKSUM_AT);
  console.log("audits " + ledger.audits + ", unbalanced " + ledger.unbalanced);
  console.log("made " + TRANSFERS + " transfers, final checksum " + $kava_edge_checksum(checksum)(accounts, names));
}

race();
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
function $kava_edge_opening(f) {
  return (...$kava_a) => { if (!($kava_is_i64($kava_a[0]))) $kava_fail("kava: type i: i64 failed (map.kava, line 65)"); return f(...$kava_a); };
}
function $kava_edge_audit(f) {
  return (...$kava_a) => { if (!(($kava_a[0] instanceof Map && Array.from($kava_a[0]).every(([$kava_key_1, $kava_value_1]) => typeof $kava_key_1 === "string" && $kava_value_1 instanceof Account)))) $kava_fail("kava: type accounts: Map<string, Account> failed (map.kava, line 69)"); return f(...$kava_a); };
}
function $kava_edge_checksum(f) {
  return (...$kava_a) => { if (!(($kava_a[0] instanceof Map && Array.from($kava_a[0]).every(([$kava_key_1, $kava_value_1]) => typeof $kava_key_1 === "string" && $kava_value_1 instanceof Account)))) $kava_fail("kava: type accounts: Map<string, Account> failed (map.kava, line 75)"); if (!((Array.isArray($kava_a[1]) && $kava_a[1].every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type names: string[] failed (map.kava, line 75)"); return f(...$kava_a); };
}
function $kava_edge_transfers(f) {
  return (...$kava_a) => { if (!(($kava_a[0] instanceof Map && Array.from($kava_a[0]).every(([$kava_key_1, $kava_value_1]) => typeof $kava_key_1 === "string" && $kava_value_1 instanceof Account)))) $kava_fail("kava: type accounts: Map<string, Account> failed (map.kava, line 87)"); if (!((Array.isArray($kava_a[1]) && $kava_a[1].every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type names: string[] failed (map.kava, line 87)"); if (!(($kava_is_record($kava_a[2], ["total", "audits", "unbalanced"]) && $kava_is_i64($kava_a[2].total) && $kava_is_i64($kava_a[2].audits) && $kava_is_i64($kava_a[2].unbalanced)))) $kava_fail("kava: type ledger: Ledger failed (map.kava, line 87)"); if (!($kava_a[3] instanceof Random)) $kava_fail("kava: type random: Random failed (map.kava, line 87)"); if (!($kava_is_i64($kava_a[4]))) $kava_fail("kava: type from: i64 failed (map.kava, line 87)"); if (!($kava_is_i64($kava_a[5]))) $kava_fail("kava: type to: i64 failed (map.kava, line 87)"); return f(...$kava_a); };
}
