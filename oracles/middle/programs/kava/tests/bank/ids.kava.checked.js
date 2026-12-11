// ids.kava: the bank race with accounts by integer id, as values (idiom c,
// kava/bank.shale): an account is a record of scalars, not a
// class; a transfer reads its two accounts out by a walk (copies),
// computes the new records, and writes them back by index. Nothing is
// shared and nothing is changed in place but the owned array's items.

const TRANSFERS = 110000000; if (!($kava_is_i64(TRANSFERS))) $kava_fail("kava: type TRANSFERS: i64 failed (ids.kava, line 7)");
const COUNT = 500; if (!($kava_is_i64(COUNT))) $kava_fail("kava: type COUNT: i64 failed (ids.kava, line 8)");
const SEED = 20261126; if (!($kava_is_i64(SEED))) $kava_fail("kava: type SEED: i64 failed (ids.kava, line 9)");
const MULTIPLIER = 48271; if (!($kava_is_i64(MULTIPLIER))) $kava_fail("kava: type MULTIPLIER: i64 failed (ids.kava, line 10)");
const MODULUS = 2147483647; if (!($kava_is_i64(MODULUS))) $kava_fail("kava: type MODULUS: i64 failed (ids.kava, line 11)");
const MAX_AMOUNT = 50000; if (!($kava_is_i64(MAX_AMOUNT))) $kava_fail("kava: type MAX_AMOUNT: i64 failed (ids.kava, line 12)");
const AUDIT_EVERY = 10000; if (!($kava_is_i64(AUDIT_EVERY))) $kava_fail("kava: type AUDIT_EVERY: i64 failed (ids.kava, line 13)");
const CHECK_AT = 100000; if (!($kava_is_i64(CHECK_AT))) $kava_fail("kava: type CHECK_AT: i64 failed (ids.kava, line 14)");
const CHECKSUM_AT = 401234543; if (!($kava_is_i64(CHECKSUM_AT))) $kava_fail("kava: type CHECKSUM_AT: i64 failed (ids.kava, line 15)");
const PRIME = 1000000007; if (!($kava_is_i64(PRIME))) $kava_fail("kava: type PRIME: i64 failed (ids.kava, line 16)");

class Random {
  seed = 0;

  constructor(seed) { if (!($kava_is_i64(seed))) $kava_fail("kava: type seed: i64 failed (ids.kava, line 21)");
    this.seed = seed;
  }

  next() {
    this.seed = $kava_rem_i64(($kava_i64(this.seed * MULTIPLIER, "`*`", "ids.kava, line 26, column 28")) , MODULUS, "`%`", "ids.kava, line 26, column 42");
    { const result = this.seed; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (ids.kava, line 25)"); return result; }
  }
}




function opening(i) {
  { const result = $kava_i64(10000 + $kava_rem_i64(($kava_i64(i * 7919, "`*`", "ids.kava, line 35, column 21")) , 90000, "`%`", "ids.kava, line 35, column 29"), "`+`", "ids.kava, line 35, column 16"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (ids.kava, line 34)"); return result; }
}

function audit(accounts) { accounts = $kava_lend(accounts, "kava: lent accounts failed: it was written (ids.kava, line 38)");
  let total = 0; if (!($kava_is_i64(total))) $kava_fail("kava: type total: i64 failed (ids.kava, line 39)");
  for (const account of $kava_live(accounts)) total = $kava_i64(total + ( account.balance), "`+=`", "ids.kava, line 40, column 41");
  { const result = total; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (ids.kava, line 38)"); return result; }
}

function checksum(accounts) { accounts = $kava_lend(accounts, "kava: lent accounts failed: it was written (ids.kava, line 44)");
  let h = 0; if (!($kava_is_i64(h))) $kava_fail("kava: type h: i64 failed (ids.kava, line 45)");
  for (const account of $kava_live(accounts)) {
    h = $kava_rem_i64(($kava_i64($kava_i64(h * 31, "`*`", "ids.kava, line 47, column 12") + account.balance, "`+`", "ids.kava, line 47, column 17")) , PRIME, "`%`", "ids.kava, line 47, column 36");
    h = $kava_rem_i64(($kava_i64($kava_i64(h * 31, "`*`", "ids.kava, line 48, column 12") + account.deposits, "`+`", "ids.kava, line 48, column 17")) , PRIME, "`%`", "ids.kava, line 48, column 37");
    h = $kava_rem_i64(($kava_i64($kava_i64(h * 31, "`*`", "ids.kava, line 49, column 12") + account.withdrawals, "`+`", "ids.kava, line 49, column 17")) , PRIME, "`%`", "ids.kava, line 49, column 40");
    h = $kava_rem_i64(($kava_i64($kava_i64(h * 31, "`*`", "ids.kava, line 50, column 12") + account.declined, "`+`", "ids.kava, line 50, column 17")) , PRIME, "`%`", "ids.kava, line 50, column 37");
  }
  { const result = h; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (ids.kava, line 44)"); return result; }
}

function transfers(accounts, ledger, random, from, to) {
  let step = from; if (!($kava_is_i64(step))) $kava_fail("kava: type step: i64 failed (ids.kava, line 56)");
  while (step < to) {
    const payer = $kava_rem_i64(random.next() , COUNT, "`%`", "ids.kava, line 58, column 38"); if (!($kava_is_i64(payer))) $kava_fail("kava: type payer: i64 failed (ids.kava, line 58)");
    const payee = $kava_rem_i64(random.next() , COUNT, "`%`", "ids.kava, line 59, column 38"); if (!($kava_is_i64(payee))) $kava_fail("kava: type payee: i64 failed (ids.kava, line 59)");
    const amount = $kava_i64($kava_rem_i64(random.next() , MAX_AMOUNT, "`%`", "ids.kava, line 60, column 39") + 1, "`+`", "ids.kava, line 60, column 52"); if (!($kava_is_i64(amount))) $kava_fail("kava: type amount: i64 failed (ids.kava, line 60)");
    if (payer !== payee) {
      // Copies of the two accounts, by one walk: an item read
      // `accounts[k]` isn't proved yet, and a helper would take `lent
      // accounts`, whose checked view is too slow to call per transfer.
      let payerAccount = { balance: 0, deposits: 0, withdrawals: 0, declined: 0 }; if (!(($kava_is_record(payerAccount, ["balance", "deposits", "withdrawals", "declined"]) && $kava_is_i64(payerAccount.balance) && $kava_is_i64(payerAccount.deposits) && $kava_is_i64(payerAccount.withdrawals) && $kava_is_i64(payerAccount.declined)))) $kava_fail("kava: type payerAccount: Account failed (ids.kava, line 65)");
      let payeeAccount = { balance: 0, deposits: 0, withdrawals: 0, declined: 0 }; if (!(($kava_is_record(payeeAccount, ["balance", "deposits", "withdrawals", "declined"]) && $kava_is_i64(payeeAccount.balance) && $kava_is_i64(payeeAccount.deposits) && $kava_is_i64(payeeAccount.withdrawals) && $kava_is_i64(payeeAccount.declined)))) $kava_fail("kava: type payeeAccount: Account failed (ids.kava, line 66)");
      let k = 0; if (!($kava_is_i64(k))) $kava_fail("kava: type k: i64 failed (ids.kava, line 67)");
      for (const a of $kava_live(accounts)) {
        if (k === payer) payerAccount = { balance: a.balance, deposits: a.deposits, withdrawals: a.withdrawals, declined: a.declined };
        if (k === payee) payeeAccount = { balance: a.balance, deposits: a.deposits, withdrawals: a.withdrawals, declined: a.declined };
        (k = $kava_i64(k + 1, "`++`", "ids.kava, line 71, column 10"), k - 1);
      }
      if (amount > payerAccount.balance) {
        $kava_slot($kava_live(accounts), (payer), "`[]`", "ids.kava, line 74, column 17").item = { balance: payerAccount.balance, deposits: payerAccount.deposits, withdrawals: payerAccount.withdrawals, declined: $kava_i64(payerAccount.declined + 1, "`+`", "ids.kava, line 74, column 164") };
      } else {
        $kava_slot($kava_live(accounts), (payer), "`[]`", "ids.kava, line 76, column 17").item = { balance: $kava_i64(payerAccount.balance - amount, "`-`", "ids.kava, line 76, column 59"), deposits: payerAccount.deposits, withdrawals: $kava_i64(payerAccount.withdrawals + 1, "`+`", "ids.kava, line 76, column 140"), declined: payerAccount.declined };
        $kava_slot($kava_live(accounts), (payee), "`[]`", "ids.kava, line 77, column 17").item = { balance: $kava_i64(payeeAccount.balance + amount, "`+`", "ids.kava, line 77, column 59"), deposits: $kava_i64(payeeAccount.deposits + 1, "`+`", "ids.kava, line 77, column 101"), withdrawals: payeeAccount.withdrawals, declined: payeeAccount.declined };
      }
    }
    step = $kava_i64(step + 1, "`+`", "ids.kava, line 80, column 17");
    if ($kava_rem_i64(step , AUDIT_EVERY, "`%`", "ids.kava, line 81, column 14") === 0) {
      ledger.audits = $kava_i64(ledger.audits + ( 1), "`+=`", "ids.kava, line 82, column 21");
      if (audit($kava_lend($kava_live(accounts), "kava: lent accounts failed: it was written (ids.kava, line 83)")) !== ledger.total) ledger.unbalanced = $kava_i64(ledger.unbalanced + ( 1), "`+=`", "ids.kava, line 83, column 68");
    }
  }
  { const result = ((v) => (accounts = $kava_poison("kava: accounts is spent: it was handed over (ids.kava, line 86)"), v))($kava_live(accounts)); if (!((Array.isArray(result) && result.every(($kava_item_1) => ($kava_is_record($kava_item_1, ["balance", "deposits", "withdrawals", "declined"]) && $kava_is_i64($kava_item_1.balance) && $kava_is_i64($kava_item_1.deposits) && $kava_is_i64($kava_item_1.withdrawals) && $kava_is_i64($kava_item_1.declined)))))) $kava_fail("kava: type result: Account[] failed (ids.kava, line 55)"); return result; }
}

function race() {
  let accounts = []; if (!((Array.isArray(accounts) && accounts.every(($kava_item_1) => ($kava_is_record($kava_item_1, ["balance", "deposits", "withdrawals", "declined"]) && $kava_is_i64($kava_item_1.balance) && $kava_is_i64($kava_item_1.deposits) && $kava_is_i64($kava_item_1.withdrawals) && $kava_is_i64($kava_item_1.declined)))))) $kava_fail("kava: type accounts: Account[] failed (ids.kava, line 90)");
  let i = 0; if (!($kava_is_i64(i))) $kava_fail("kava: type i: i64 failed (ids.kava, line 91)");
  while (i < COUNT) {
    $kava_live(accounts).push({ balance: $kava_edge_opening(opening)(i), deposits: 0, withdrawals: 0, declined: 0 });
    i = $kava_i64(i + 1, "`+`", "ids.kava, line 94, column 11");
  }
  let ledger = { total: $kava_edge_audit(audit)($kava_lend($kava_live(accounts), "kava: lent accounts failed: it was written (ids.kava, line 96)")), audits: 0, unbalanced: 0 }; if (!(($kava_is_record(ledger, ["total", "audits", "unbalanced"]) && $kava_is_i64(ledger.total) && $kava_is_i64(ledger.audits) && $kava_is_i64(ledger.unbalanced)))) $kava_fail("kava: type ledger: Ledger failed (ids.kava, line 96)");
  let random = new Random(SEED); if (!(random instanceof Random)) $kava_fail("kava: type random: Random failed (ids.kava, line 97)");
  accounts = $kava_edge_transfers(transfers)(((v) => (accounts = $kava_poison("kava: accounts is spent: it was handed over (ids.kava, line 98)"), v))($kava_live(accounts)), ledger, random, 0, CHECK_AT);
  const early = $kava_edge_checksum(checksum)($kava_lend($kava_live(accounts), "kava: lent accounts failed: it was written (ids.kava, line 99)")); if (!($kava_is_i64(early))) $kava_fail("kava: type early: i64 failed (ids.kava, line 99)");
  accounts = $kava_edge_transfers(transfers)(((v) => (accounts = $kava_poison("kava: accounts is spent: it was handed over (ids.kava, line 100)"), v))($kava_live(accounts)), ledger, random, CHECK_AT, TRANSFERS);

  console.log(early === CHECKSUM_AT ? "checksum after " + CHECK_AT + " transfers " + early + ", as expected" : "checksum after " + CHECK_AT + " transfers " + early + ", not " + CHECKSUM_AT);
  console.log("audits " + ledger.audits + ", unbalanced " + ledger.unbalanced);
  console.log("made " + TRANSFERS + " transfers, final checksum " + $kava_edge_checksum(checksum)($kava_lend($kava_live(accounts), "kava: lent accounts failed: it was written (ids.kava, line 104)")));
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
  return (...$kava_a) => { if (!($kava_is_i64($kava_a[0]))) $kava_fail("kava: type i: i64 failed (ids.kava, line 34)"); return f(...$kava_a); };
}
function $kava_edge_audit(f) {
  return (...$kava_a) => { if (!((Array.isArray($kava_a[0]) && $kava_a[0].every(($kava_item_1) => ($kava_is_record($kava_item_1, ["balance", "deposits", "withdrawals", "declined"]) && $kava_is_i64($kava_item_1.balance) && $kava_is_i64($kava_item_1.deposits) && $kava_is_i64($kava_item_1.withdrawals) && $kava_is_i64($kava_item_1.declined)))))) $kava_fail("kava: type accounts: Account[] failed (ids.kava, line 38)"); return f(...$kava_a); };
}
function $kava_edge_checksum(f) {
  return (...$kava_a) => { if (!((Array.isArray($kava_a[0]) && $kava_a[0].every(($kava_item_1) => ($kava_is_record($kava_item_1, ["balance", "deposits", "withdrawals", "declined"]) && $kava_is_i64($kava_item_1.balance) && $kava_is_i64($kava_item_1.deposits) && $kava_is_i64($kava_item_1.withdrawals) && $kava_is_i64($kava_item_1.declined)))))) $kava_fail("kava: type accounts: Account[] failed (ids.kava, line 44)"); return f(...$kava_a); };
}
function $kava_edge_transfers(f) {
  return (...$kava_a) => { if (!((Array.isArray($kava_a[0]) && $kava_a[0].every(($kava_item_1) => ($kava_is_record($kava_item_1, ["balance", "deposits", "withdrawals", "declined"]) && $kava_is_i64($kava_item_1.balance) && $kava_is_i64($kava_item_1.deposits) && $kava_is_i64($kava_item_1.withdrawals) && $kava_is_i64($kava_item_1.declined)))))) $kava_fail("kava: type accounts: Account[] failed (ids.kava, line 55)"); if (!(($kava_is_record($kava_a[1], ["total", "audits", "unbalanced"]) && $kava_is_i64($kava_a[1].total) && $kava_is_i64($kava_a[1].audits) && $kava_is_i64($kava_a[1].unbalanced)))) $kava_fail("kava: type ledger: Ledger failed (ids.kava, line 55)"); if (!($kava_a[2] instanceof Random)) $kava_fail("kava: type random: Random failed (ids.kava, line 55)"); if (!($kava_is_i64($kava_a[3]))) $kava_fail("kava: type from: i64 failed (ids.kava, line 55)"); if (!($kava_is_i64($kava_a[4]))) $kava_fail("kava: type to: i64 failed (ids.kava, line 55)"); return f(...$kava_a); };
}
