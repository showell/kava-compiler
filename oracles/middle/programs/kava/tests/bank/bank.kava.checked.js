// bank.kava: benchmark_races/bank/bank_race.js in typed KavaScript, held by
// kava/bank.shale to print what node prints running the original.
//
// The idiom (b, kava/bank.shale's header names each): the bank is
// one owned value, a record of its accounts, ledger and generator; the
// transfers take it (`own bank`) and hand it back, so no function changes
// anything it didn't create or wasn't handed. The two accounts a transfer
// changes are never held at once: one walk finds the payer and withdraws,
// a second finds the payee and deposits.
//
// Where the types made it differ from the original:
//   - The accounts are an `Account[]` found by their place, not a
//     dictionary keyed by name: a Map's items have no type yet, and a typed
//     Account can't enter an untyped one. The names "acct-0" ... are made
//     and kept on the accounts, but nothing looks them up.
//   - An item read `accounts[k]` is refused until range proofs come, so
//     every lookup is a `for...of` walk, O(COUNT) a transfer, where the
//     original's is O(1).
//   - Every number is an i64: a seed times the multiplier is below 2^47,
//     and the checksum's `h * 31 + x` below 2^35.

const TRANSFERS = 110000000; if (!($kava_is_i64(TRANSFERS))) $kava_fail("kava: type TRANSFERS: i64 failed (bank.kava, line 22)");
const COUNT = 500; if (!($kava_is_i64(COUNT))) $kava_fail("kava: type COUNT: i64 failed (bank.kava, line 23)");
const SEED = 20261126; if (!($kava_is_i64(SEED))) $kava_fail("kava: type SEED: i64 failed (bank.kava, line 24)");
const MULTIPLIER = 48271; if (!($kava_is_i64(MULTIPLIER))) $kava_fail("kava: type MULTIPLIER: i64 failed (bank.kava, line 25)");
const MODULUS = 2147483647; if (!($kava_is_i64(MODULUS))) $kava_fail("kava: type MODULUS: i64 failed (bank.kava, line 26)");
const MAX_AMOUNT = 50000; if (!($kava_is_i64(MAX_AMOUNT))) $kava_fail("kava: type MAX_AMOUNT: i64 failed (bank.kava, line 27)");
const AUDIT_EVERY = 10000; if (!($kava_is_i64(AUDIT_EVERY))) $kava_fail("kava: type AUDIT_EVERY: i64 failed (bank.kava, line 28)");
const CHECK_AT = 100000; if (!($kava_is_i64(CHECK_AT))) $kava_fail("kava: type CHECK_AT: i64 failed (bank.kava, line 29)");
const CHECKSUM_AT = 401234543; if (!($kava_is_i64(CHECKSUM_AT))) $kava_fail("kava: type CHECKSUM_AT: i64 failed (bank.kava, line 30)");
const PRIME = 1000000007; if (!($kava_is_i64(PRIME))) $kava_fail("kava: type PRIME: i64 failed (bank.kava, line 31)");

class Account {
  name = "";
  balance = 0;
  deposits = 0;
  withdrawals = 0;
  declined = 0;

  constructor(name, balance) { if (!(typeof name === "string")) $kava_fail("kava: type name: string failed (bank.kava, line 40)"); if (!($kava_is_i64(balance))) $kava_fail("kava: type balance: i64 failed (bank.kava, line 40)");
    this.name = name;
    this.balance = balance;
  }

  deposit(amount) { if (!($kava_is_i64(amount))) $kava_fail("kava: type amount: i64 failed (bank.kava, line 45)");
    this.balance = $kava_i64(this.balance + ( amount), "`+=`", "bank.kava, line 46, column 18");
    this.deposits = $kava_i64(this.deposits + ( 1), "`+=`", "bank.kava, line 47, column 19");
  }

  // Whether the money left: false, and a decline counted, when the balance
  // is short.
  withdraw(amount) { if (!($kava_is_i64(amount))) $kava_fail("kava: type amount: i64 failed (bank.kava, line 52)");
    if (amount > this.balance) {
      this.declined = $kava_i64(this.declined + ( 1), "`+=`", "bank.kava, line 54, column 21");
      { const result = false; if (!(typeof result === "boolean")) $kava_fail("kava: type result: boolean failed (bank.kava, line 52)"); return result; }
    }
    this.balance = $kava_i64(this.balance - ( amount), "`-=`", "bank.kava, line 57, column 18");
    this.withdrawals = $kava_i64(this.withdrawals + ( 1), "`+=`", "bank.kava, line 58, column 22");
    { const result = true; if (!(typeof result === "boolean")) $kava_fail("kava: type result: boolean failed (bank.kava, line 52)"); return result; }
  }
}

class Random {
  seed = 0;

  constructor(seed) { if (!($kava_is_i64(seed))) $kava_fail("kava: type seed: i64 failed (bank.kava, line 66)");
    this.seed = seed;
  }

  next() {
    this.seed = $kava_rem_i64(($kava_i64(this.seed * MULTIPLIER, "`*`", "bank.kava, line 71, column 28")) , MODULUS, "`%`", "bank.kava, line 71, column 42");
    { const result = this.seed; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (bank.kava, line 70)"); return result; }
  }
}




function opening(i) {
  { const result = $kava_i64(10000 + $kava_rem_i64(($kava_i64(i * 7919, "`*`", "bank.kava, line 80, column 21")) , 90000, "`%`", "bank.kava, line 80, column 29"), "`+`", "bank.kava, line 80, column 16"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (bank.kava, line 79)"); return result; }
}

function audit(accounts) { accounts = $kava_lend(accounts, "kava: lent accounts failed: it was written (bank.kava, line 83)");
  let total = 0; if (!($kava_is_i64(total))) $kava_fail("kava: type total: i64 failed (bank.kava, line 84)");
  for (const account of $kava_live(accounts)) total = $kava_i64(total + ( account.balance), "`+=`", "bank.kava, line 85, column 41");
  { const result = total; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (bank.kava, line 83)"); return result; }
}

function checksum(accounts) { accounts = $kava_lend(accounts, "kava: lent accounts failed: it was written (bank.kava, line 89)");
  let h = 0; if (!($kava_is_i64(h))) $kava_fail("kava: type h: i64 failed (bank.kava, line 90)");
  for (const account of $kava_live(accounts)) {
    h = $kava_rem_i64(($kava_i64($kava_i64(h * 31, "`*`", "bank.kava, line 92, column 12") + account.balance, "`+`", "bank.kava, line 92, column 17")) , PRIME, "`%`", "bank.kava, line 92, column 36");
    h = $kava_rem_i64(($kava_i64($kava_i64(h * 31, "`*`", "bank.kava, line 93, column 12") + account.deposits, "`+`", "bank.kava, line 93, column 17")) , PRIME, "`%`", "bank.kava, line 93, column 37");
    h = $kava_rem_i64(($kava_i64($kava_i64(h * 31, "`*`", "bank.kava, line 94, column 12") + account.withdrawals, "`+`", "bank.kava, line 94, column 17")) , PRIME, "`%`", "bank.kava, line 94, column 40");
    h = $kava_rem_i64(($kava_i64($kava_i64(h * 31, "`*`", "bank.kava, line 95, column 12") + account.declined, "`+`", "bank.kava, line 95, column 17")) , PRIME, "`%`", "bank.kava, line 95, column 37");
  }
  { const result = h; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (bank.kava, line 89)"); return result; }
}

// Whether the account at `payer` paid `amount`: its withdraw, found by a walk.
function withdrawn(bank, payer, amount) {
  let k = 0; if (!($kava_is_i64(k))) $kava_fail("kava: type k: i64 failed (bank.kava, line 102)");
  for (const account of $kava_live(bank).accounts) {
    if (k === payer) { const result = account.withdraw(amount); if (!(typeof result === "boolean")) $kava_fail("kava: type result: boolean failed (bank.kava, line 101)"); return result; }
    (k = $kava_i64(k + 1, "`++`", "bank.kava, line 105, column 6"), k - 1);
  }
  { const result = false; if (!(typeof result === "boolean")) $kava_fail("kava: type result: boolean failed (bank.kava, line 101)"); return result; }
}

function deposited(bank, payee, amount) {
  let k = 0; if (!($kava_is_i64(k))) $kava_fail("kava: type k: i64 failed (bank.kava, line 111)");
  for (const account of $kava_live(bank).accounts) {
    if (k === payee) {
      account.deposit(amount);
      { const result = true; if (!(typeof result === "boolean")) $kava_fail("kava: type result: boolean failed (bank.kava, line 110)"); return result; }
    }
    (k = $kava_i64(k + 1, "`++`", "bank.kava, line 117, column 6"), k - 1);
  }
  { const result = false; if (!(typeof result === "boolean")) $kava_fail("kava: type result: boolean failed (bank.kava, line 110)"); return result; }
}

// The bank after the transfers numbered from + 1 to `to`. An audit follows
// every AUDIT_EVERY-th transfer.
function transfers(bank, from, to) {
  let step = from; if (!($kava_is_i64(step))) $kava_fail("kava: type step: i64 failed (bank.kava, line 125)");
  while (step < to) {
    const payer = $kava_rem_i64($kava_live(bank).random.next() , COUNT, "`%`", "bank.kava, line 127, column 43"); if (!($kava_is_i64(payer))) $kava_fail("kava: type payer: i64 failed (bank.kava, line 127)");
    const payee = $kava_rem_i64($kava_live(bank).random.next() , COUNT, "`%`", "bank.kava, line 128, column 43"); if (!($kava_is_i64(payee))) $kava_fail("kava: type payee: i64 failed (bank.kava, line 128)");
    const amount = $kava_i64($kava_rem_i64($kava_live(bank).random.next() , MAX_AMOUNT, "`%`", "bank.kava, line 129, column 44") + 1, "`+`", "bank.kava, line 129, column 57"); if (!($kava_is_i64(amount))) $kava_fail("kava: type amount: i64 failed (bank.kava, line 129)");
    if (payer !== payee && withdrawn($kava_live(bank), payer, amount)) deposited($kava_live(bank), payee, amount);
    step = $kava_i64(step + 1, "`+`", "bank.kava, line 131, column 17");
    if ($kava_rem_i64(step , AUDIT_EVERY, "`%`", "bank.kava, line 132, column 14") === 0) {
      $kava_live(bank).ledger.audits = $kava_i64(bank.ledger.audits + ( 1), "`+=`", "bank.kava, line 133, column 26");
      if (audit($kava_lend($kava_live(bank).accounts, "kava: lent bank.accounts failed: it was written (bank.kava, line 134)")) !== $kava_live(bank).ledger.total) $kava_live(bank).ledger.unbalanced = $kava_i64(bank.ledger.unbalanced + ( 1), "`+=`", "bank.kava, line 134, column 83");
    }
  }
  { const result = ((v) => (bank = $kava_poison("kava: bank is spent: it was handed over (bank.kava, line 137)"), v))($kava_live(bank)); if (!(($kava_is_record(result, ["accounts", "ledger", "random"]) && (Array.isArray(result.accounts) && result.accounts.every(($kava_item_1) => $kava_item_1 instanceof Account)) && ($kava_is_record(result.ledger, ["total", "audits", "unbalanced"]) && $kava_is_i64(result.ledger.total) && $kava_is_i64(result.ledger.audits) && $kava_is_i64(result.ledger.unbalanced)) && result.random instanceof Random))) $kava_fail("kava: type result: Bank failed (bank.kava, line 124)"); return result; }
}

function race() {
  let accounts = []; if (!((Array.isArray(accounts) && accounts.every(($kava_item_1) => $kava_item_1 instanceof Account)))) $kava_fail("kava: type accounts: Account[] failed (bank.kava, line 141)");
  let i = 0; if (!($kava_is_i64(i))) $kava_fail("kava: type i: i64 failed (bank.kava, line 142)");
  while (i < COUNT) {
    $kava_live(accounts).push(new Account("acct-" + i, $kava_edge_opening(opening)(i)));
    i = $kava_i64(i + 1, "`+`", "bank.kava, line 145, column 11");
  }
  const total = $kava_edge_audit(audit)($kava_lend($kava_live(accounts), "kava: lent accounts failed: it was written (bank.kava, line 147)")); if (!($kava_is_i64(total))) $kava_fail("kava: type total: i64 failed (bank.kava, line 147)");
  let bank = { accounts: ((v) => (accounts = $kava_poison("kava: accounts is spent: it was handed over (bank.kava, line 148)"), v))($kava_live(accounts)), ledger: { total: total, audits: 0, unbalanced: 0 }, random: new Random(SEED) }; if (!(($kava_is_record(bank, ["accounts", "ledger", "random"]) && (Array.isArray(bank.accounts) && bank.accounts.every(($kava_item_1) => $kava_item_1 instanceof Account)) && ($kava_is_record(bank.ledger, ["total", "audits", "unbalanced"]) && $kava_is_i64(bank.ledger.total) && $kava_is_i64(bank.ledger.audits) && $kava_is_i64(bank.ledger.unbalanced)) && bank.random instanceof Random))) $kava_fail("kava: type bank: Bank failed (bank.kava, line 148)");
  bank = $kava_edge_transfers(transfers)(((v) => (bank = $kava_poison("kava: bank is spent: it was handed over (bank.kava, line 149)"), v))($kava_live(bank)), 0, CHECK_AT);
  const early = $kava_edge_checksum(checksum)($kava_lend($kava_live(bank).accounts, "kava: lent bank.accounts failed: it was written (bank.kava, line 150)")); if (!($kava_is_i64(early))) $kava_fail("kava: type early: i64 failed (bank.kava, line 150)");
  bank = $kava_edge_transfers(transfers)(((v) => (bank = $kava_poison("kava: bank is spent: it was handed over (bank.kava, line 151)"), v))($kava_live(bank)), CHECK_AT, TRANSFERS);

  console.log(early === CHECKSUM_AT ? "checksum after " + CHECK_AT + " transfers " + early + ", as expected" : "checksum after " + CHECK_AT + " transfers " + early + ", not " + CHECKSUM_AT);
  console.log("audits " + $kava_live(bank).ledger.audits + ", unbalanced " + $kava_live(bank).ledger.unbalanced);
  console.log("made " + TRANSFERS + " transfers, final checksum " + $kava_edge_checksum(checksum)($kava_lend($kava_live(bank).accounts, "kava: lent bank.accounts failed: it was written (bank.kava, line 155)")));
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
  return (...$kava_a) => { if (!($kava_is_i64($kava_a[0]))) $kava_fail("kava: type i: i64 failed (bank.kava, line 79)"); return f(...$kava_a); };
}
function $kava_edge_audit(f) {
  return (...$kava_a) => { if (!((Array.isArray($kava_a[0]) && $kava_a[0].every(($kava_item_1) => $kava_item_1 instanceof Account)))) $kava_fail("kava: type accounts: Account[] failed (bank.kava, line 83)"); return f(...$kava_a); };
}
function $kava_edge_checksum(f) {
  return (...$kava_a) => { if (!((Array.isArray($kava_a[0]) && $kava_a[0].every(($kava_item_1) => $kava_item_1 instanceof Account)))) $kava_fail("kava: type accounts: Account[] failed (bank.kava, line 89)"); return f(...$kava_a); };
}
function $kava_edge_transfers(f) {
  return (...$kava_a) => { if (!(($kava_is_record($kava_a[0], ["accounts", "ledger", "random"]) && (Array.isArray($kava_a[0].accounts) && $kava_a[0].accounts.every(($kava_item_1) => $kava_item_1 instanceof Account)) && ($kava_is_record($kava_a[0].ledger, ["total", "audits", "unbalanced"]) && $kava_is_i64($kava_a[0].ledger.total) && $kava_is_i64($kava_a[0].ledger.audits) && $kava_is_i64($kava_a[0].ledger.unbalanced)) && $kava_a[0].random instanceof Random))) $kava_fail("kava: type bank: Bank failed (bank.kava, line 124)"); if (!($kava_is_i64($kava_a[1]))) $kava_fail("kava: type from: i64 failed (bank.kava, line 124)"); if (!($kava_is_i64($kava_a[2]))) $kava_fail("kava: type to: i64 failed (bank.kava, line 124)"); return f(...$kava_a); };
}
