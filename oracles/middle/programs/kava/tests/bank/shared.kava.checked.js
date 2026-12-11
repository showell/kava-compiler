// shared.kava: the bank race with the original's shared mutation (idiom d,
// kava/bank.shale): nothing is owned, so `at` hands back an
// account the array still holds, and the transfer changes two of them at
// once, as the JavaScript does. kava accepts it: ownership is opt-in.

const TRANSFERS = 110000000; if (!($kava_is_i64(TRANSFERS))) $kava_fail("kava: type TRANSFERS: i64 failed (shared.kava, line 6)");
const COUNT = 500; if (!($kava_is_i64(COUNT))) $kava_fail("kava: type COUNT: i64 failed (shared.kava, line 7)");
const SEED = 20261126; if (!($kava_is_i64(SEED))) $kava_fail("kava: type SEED: i64 failed (shared.kava, line 8)");
const MULTIPLIER = 48271; if (!($kava_is_i64(MULTIPLIER))) $kava_fail("kava: type MULTIPLIER: i64 failed (shared.kava, line 9)");
const MODULUS = 2147483647; if (!($kava_is_i64(MODULUS))) $kava_fail("kava: type MODULUS: i64 failed (shared.kava, line 10)");
const MAX_AMOUNT = 50000; if (!($kava_is_i64(MAX_AMOUNT))) $kava_fail("kava: type MAX_AMOUNT: i64 failed (shared.kava, line 11)");
const AUDIT_EVERY = 10000; if (!($kava_is_i64(AUDIT_EVERY))) $kava_fail("kava: type AUDIT_EVERY: i64 failed (shared.kava, line 12)");
const CHECK_AT = 100000; if (!($kava_is_i64(CHECK_AT))) $kava_fail("kava: type CHECK_AT: i64 failed (shared.kava, line 13)");
const CHECKSUM_AT = 401234543; if (!($kava_is_i64(CHECKSUM_AT))) $kava_fail("kava: type CHECKSUM_AT: i64 failed (shared.kava, line 14)");
const PRIME = 1000000007; if (!($kava_is_i64(PRIME))) $kava_fail("kava: type PRIME: i64 failed (shared.kava, line 15)");

class Account {
  name = "";
  balance = 0;
  deposits = 0;
  withdrawals = 0;
  declined = 0;

  constructor(name, balance) { if (!(typeof name === "string")) $kava_fail("kava: type name: string failed (shared.kava, line 24)"); if (!($kava_is_i64(balance))) $kava_fail("kava: type balance: i64 failed (shared.kava, line 24)");
    this.name = name;
    this.balance = balance;
  }

  deposit(amount) { if (!($kava_is_i64(amount))) $kava_fail("kava: type amount: i64 failed (shared.kava, line 29)");
    this.balance = $kava_i64(this.balance + ( amount), "`+=`", "shared.kava, line 30, column 18");
    this.deposits = $kava_i64(this.deposits + ( 1), "`+=`", "shared.kava, line 31, column 19");
  }

  // Whether the money left: false, and a decline counted, when the balance
  // is short.
  withdraw(amount) { if (!($kava_is_i64(amount))) $kava_fail("kava: type amount: i64 failed (shared.kava, line 36)");
    if (amount > this.balance) {
      this.declined = $kava_i64(this.declined + ( 1), "`+=`", "shared.kava, line 38, column 21");
      { const result = false; if (!(typeof result === "boolean")) $kava_fail("kava: type result: boolean failed (shared.kava, line 36)"); return result; }
    }
    this.balance = $kava_i64(this.balance - ( amount), "`-=`", "shared.kava, line 41, column 18");
    this.withdrawals = $kava_i64(this.withdrawals + ( 1), "`+=`", "shared.kava, line 42, column 22");
    { const result = true; if (!(typeof result === "boolean")) $kava_fail("kava: type result: boolean failed (shared.kava, line 36)"); return result; }
  }
}

class Random {
  seed = 0;

  constructor(seed) { if (!($kava_is_i64(seed))) $kava_fail("kava: type seed: i64 failed (shared.kava, line 50)");
    this.seed = seed;
  }

  next() {
    this.seed = $kava_rem_i64(($kava_i64(this.seed * MULTIPLIER, "`*`", "shared.kava, line 55, column 28")) , MODULUS, "`%`", "shared.kava, line 55, column 42");
    { const result = this.seed; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (shared.kava, line 54)"); return result; }
  }
}



function opening(i) {
  { const result = $kava_i64(10000 + $kava_rem_i64(($kava_i64(i * 7919, "`*`", "shared.kava, line 63, column 21")) , 90000, "`%`", "shared.kava, line 63, column 29"), "`+`", "shared.kava, line 63, column 16"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (shared.kava, line 62)"); return result; }
}

function audit(accounts) {
  let total = 0; if (!($kava_is_i64(total))) $kava_fail("kava: type total: i64 failed (shared.kava, line 67)");
  for (const account of accounts) total = $kava_i64(total + ( account.balance), "`+=`", "shared.kava, line 68, column 41");
  { const result = total; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (shared.kava, line 66)"); return result; }
}

function checksum(accounts) {
  let h = 0; if (!($kava_is_i64(h))) $kava_fail("kava: type h: i64 failed (shared.kava, line 73)");
  for (const account of accounts) {
    h = $kava_rem_i64(($kava_i64($kava_i64(h * 31, "`*`", "shared.kava, line 75, column 12") + account.balance, "`+`", "shared.kava, line 75, column 17")) , PRIME, "`%`", "shared.kava, line 75, column 36");
    h = $kava_rem_i64(($kava_i64($kava_i64(h * 31, "`*`", "shared.kava, line 76, column 12") + account.deposits, "`+`", "shared.kava, line 76, column 17")) , PRIME, "`%`", "shared.kava, line 76, column 37");
    h = $kava_rem_i64(($kava_i64($kava_i64(h * 31, "`*`", "shared.kava, line 77, column 12") + account.withdrawals, "`+`", "shared.kava, line 77, column 17")) , PRIME, "`%`", "shared.kava, line 77, column 40");
    h = $kava_rem_i64(($kava_i64($kava_i64(h * 31, "`*`", "shared.kava, line 78, column 12") + account.declined, "`+`", "shared.kava, line 78, column 17")) , PRIME, "`%`", "shared.kava, line 78, column 37");
  }
  { const result = h; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (shared.kava, line 72)"); return result; }
}

// The account at place `k`, shared with the array: a walk, since an item
// read `accounts[k]` isn't proved yet.
function at(accounts, k) {
  let i = 0; if (!($kava_is_i64(i))) $kava_fail("kava: type i: i64 failed (shared.kava, line 86)");
  for (const account of accounts) {
    if (i === k) { const result = account; if (!(result instanceof Account)) $kava_fail("kava: type result: Account failed (shared.kava, line 85)"); return result; }
    (i = $kava_i64(i + 1, "`++`", "shared.kava, line 89, column 6"), i - 1);
  }
  { const result = new Account("none", 0); if (!(result instanceof Account)) $kava_fail("kava: type result: Account failed (shared.kava, line 85)"); return result; }
}

function transfers(accounts, ledger, random, from, to) {
  let step = from; if (!($kava_is_i64(step))) $kava_fail("kava: type step: i64 failed (shared.kava, line 95)");
  while (step < to) {
    const payer = at(accounts, $kava_rem_i64(random.next() , COUNT, "`%`", "shared.kava, line 97, column 55")); if (!(payer instanceof Account)) $kava_fail("kava: type payer: Account failed (shared.kava, line 97)");
    const payee = at(accounts, $kava_rem_i64(random.next() , COUNT, "`%`", "shared.kava, line 98, column 55")); if (!(payee instanceof Account)) $kava_fail("kava: type payee: Account failed (shared.kava, line 98)");
    const amount = $kava_i64($kava_rem_i64(random.next() , MAX_AMOUNT, "`%`", "shared.kava, line 99, column 39") + 1, "`+`", "shared.kava, line 99, column 52"); if (!($kava_is_i64(amount))) $kava_fail("kava: type amount: i64 failed (shared.kava, line 99)");
    if (payer !== payee && payer.withdraw(amount)) payee.deposit(amount);
    step = $kava_i64(step + 1, "`+`", "shared.kava, line 101, column 17");
    if ($kava_rem_i64(step , AUDIT_EVERY, "`%`", "shared.kava, line 102, column 14") === 0) {
      ledger.audits = $kava_i64(ledger.audits + ( 1), "`+=`", "shared.kava, line 103, column 21");
      if (audit(accounts) !== ledger.total) ledger.unbalanced = $kava_i64(ledger.unbalanced + ( 1), "`+=`", "shared.kava, line 104, column 63");
    }
  }
}

function race() {
  const accounts = []; if (!((Array.isArray(accounts) && accounts.every(($kava_item_1) => $kava_item_1 instanceof Account)))) $kava_fail("kava: type accounts: Account[] failed (shared.kava, line 110)");
  let i = 0; if (!($kava_is_i64(i))) $kava_fail("kava: type i: i64 failed (shared.kava, line 111)");
  while (i < COUNT) {
    accounts.push(new Account("acct-" + i, $kava_edge_opening(opening)(i)));
    i = $kava_i64(i + 1, "`+`", "shared.kava, line 114, column 11");
  }
  const ledger = { total: $kava_edge_audit(audit)(accounts), audits: 0, unbalanced: 0 }; if (!(($kava_is_record(ledger, ["total", "audits", "unbalanced"]) && $kava_is_i64(ledger.total) && $kava_is_i64(ledger.audits) && $kava_is_i64(ledger.unbalanced)))) $kava_fail("kava: type ledger: Ledger failed (shared.kava, line 116)");
  const random = new Random(SEED); if (!(random instanceof Random)) $kava_fail("kava: type random: Random failed (shared.kava, line 117)");
  $kava_edge_transfers(transfers)(accounts, ledger, random, 0, CHECK_AT);
  const early = $kava_edge_checksum(checksum)(accounts); if (!($kava_is_i64(early))) $kava_fail("kava: type early: i64 failed (shared.kava, line 119)");
  $kava_edge_transfers(transfers)(accounts, ledger, random, CHECK_AT, TRANSFERS);

  console.log(early === CHECKSUM_AT ? "checksum after " + CHECK_AT + " transfers " + early + ", as expected" : "checksum after " + CHECK_AT + " transfers " + early + ", not " + CHECKSUM_AT);
  console.log("audits " + ledger.audits + ", unbalanced " + ledger.unbalanced);
  console.log("made " + TRANSFERS + " transfers, final checksum " + $kava_edge_checksum(checksum)(accounts));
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
  return (...$kava_a) => { if (!($kava_is_i64($kava_a[0]))) $kava_fail("kava: type i: i64 failed (shared.kava, line 62)"); return f(...$kava_a); };
}
function $kava_edge_audit(f) {
  return (...$kava_a) => { if (!((Array.isArray($kava_a[0]) && $kava_a[0].every(($kava_item_1) => $kava_item_1 instanceof Account)))) $kava_fail("kava: type accounts: Account[] failed (shared.kava, line 66)"); return f(...$kava_a); };
}
function $kava_edge_checksum(f) {
  return (...$kava_a) => { if (!((Array.isArray($kava_a[0]) && $kava_a[0].every(($kava_item_1) => $kava_item_1 instanceof Account)))) $kava_fail("kava: type accounts: Account[] failed (shared.kava, line 72)"); return f(...$kava_a); };
}
function $kava_edge_transfers(f) {
  return (...$kava_a) => { if (!((Array.isArray($kava_a[0]) && $kava_a[0].every(($kava_item_1) => $kava_item_1 instanceof Account)))) $kava_fail("kava: type accounts: Account[] failed (shared.kava, line 94)"); if (!(($kava_is_record($kava_a[1], ["total", "audits", "unbalanced"]) && $kava_is_i64($kava_a[1].total) && $kava_is_i64($kava_a[1].audits) && $kava_is_i64($kava_a[1].unbalanced)))) $kava_fail("kava: type ledger: Ledger failed (shared.kava, line 94)"); if (!($kava_a[2] instanceof Random)) $kava_fail("kava: type random: Random failed (shared.kava, line 94)"); if (!($kava_is_i64($kava_a[3]))) $kava_fail("kava: type from: i64 failed (shared.kava, line 94)"); if (!($kava_is_i64($kava_a[4]))) $kava_fail("kava: type to: i64 failed (shared.kava, line 94)"); return f(...$kava_a); };
}
