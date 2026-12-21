// arguments: 100000
// bank.kava: the bank race's kava contestant (benchmark_races/bank/README.md),
// a port of roc-js-interpreter's benchmark_roc_programs/bank_race.roc, raced
// against benchmark_roc_programs/bank_race_wasm.roc. A bank ledger makes N
// transfers: 500 accounts in a Map keyed by name ("acct-217"), a Park-Miller
// generator (seed * 48271 mod 2^31 - 1) drawing each transfer's payer, payee
// and amount, both accounts looked up by name, and the money moved or a
// decline counted. An audit after every 10,000th transfer walks the Map's
// keys and sums the balances. It prints three lines: the checksum after the
// first 100,000 transfers beside the one computed offline, the audits and
// how many found another total, and the transfers made and the checksum then.
// N is the run's argument, as benchmark_races/run_wasm_race.shale gives it to
// both contestants, so no compiler knows it before the run; with none, the
// run is the full size.
//
// An account is a record and its changes are functions taking it `inout`,
// the shape of bank_race.roc's nominal record (bank_race.js, the original,
// has a class).

const TRANSFERS = 110000000;
const ACCOUNT_COUNT = 500;
const FIRST_SEED = 20261126;
const MULTIPLIER = 48271;
// 2^31 - 1.
const MODULUS = 2147483647;
// A transfer is 1 to 50000 cents.
const LARGEST_AMOUNT = 50000;
const AUDIT_EVERY = 10000;
const CHECK_AT = 100000;
// Computed offline: node benchmark_races/bank/verify.js 100000 (roc-js-interpreter).
const CHECKSUM_AT = 401234543;
const PRIME = 1000000007;

// An account: its name, its balance in whole cents, and how many deposits,
// withdrawals and declines it has seen.


// The account after `amount` came in.
function deposit(account, amount) {
  account.balance = account.balance + amount;
  account.deposits = account.deposits + 1;
}

// Whether the money left: false, and a decline counted, when the balance is
// short.
function withdraw(account, amount) {
  if (amount > account.balance) {
    account.declined = account.declined + 1;
    return false;
  }
  account.balance = account.balance - amount;
  account.withdrawals = account.withdrawals + 1;
  return true;
}

// The Park-Miller generator. Its seed is the number it last drew.


function next(random) {
  random.seed = (random.seed * MULTIPLIER) % MODULUS;
}

// The ledger's counts: the opening total every audit must find, the audits
// made, and how many found another total.


// An account's opening balance, in cents: 100.00 to 999.99 dollars.
function opening(number) {
  return 10000 + (number * 7919) % 90000;
}

// The sum of every balance, walking the Map's own keys.
function audit(accounts) {
  let total = 0;
  for (const name of accounts.keys()) total = total + accounts.get(name).balance;
  return total;
}

// Every account's balance and counters, in the names' order, folded below
// the prime.
function checksum(accounts, names) {
  let folded = 0;
  for (const name of names) {
    const account = accounts.get(name);
    folded = (folded * 31 + account.balance) % PRIME;
    folded = (folded * 31 + account.deposits) % PRIME;
    folded = (folded * 31 + account.withdrawals) % PRIME;
    folded = (folded * 31 + account.declined) % PRIME;
  }
  return folded;
}

// The transfers numbered from + 1 to `to`. An audit follows every
// AUDIT_EVERY-th transfer.
function transfers(accounts, names, ledger, random, from, to) {
  let step = from;
  while (step < to) {
    next(random);
    const payerName = names[random.seed % ACCOUNT_COUNT];
    next(random);
    const payeeName = names[random.seed % ACCOUNT_COUNT];
    next(random);
    const amount = random.seed % LARGEST_AMOUNT + 1;
    const payer = accounts.get(payerName);
    const payee = accounts.get(payeeName);
    if (payerName !== payeeName) {
      if (withdraw(payer, amount)) deposit(payee, amount);
    }
    step = step + 1;
    if (step % AUDIT_EVERY === 0) {
      ledger.audits = ledger.audits + 1;
      if (audit(accounts) !== ledger.total) ledger.unbalanced = ledger.unbalanced + 1;
    }
  }
}

// N, read whole from the run's argument: `toI64` of a fraction or NaN
// traps, as Roc's `U64.from_str` crashes. Below CHECK_AT, Roc crashes with
// its usage line; typed KavaScript can't exit, so it prints the line and
// makes no transfers, and the race's check fails it.
const count = process.argv.length > 2 ? (Number(process.argv[2])) : TRANSFERS;
if (count < CHECK_AT) console.log("usage: bank N, N at least " + CHECK_AT);
else {
  // The bank at the start: every account opened, the generator seeded.
  const names = [];
  const accounts = new Map();
  for (let number = 0; number < ACCOUNT_COUNT; ++number) {
    const name = "acct-" + number;
    names.push(name);
    accounts.set(name, { name: name, balance: opening(number), deposits: 0, withdrawals: 0, declined: 0 });
  }
  const ledger = { total: audit(accounts), audits: 0, unbalanced: 0 };
  const random = { seed: FIRST_SEED };
  // The first CHECK_AT transfers, to the count's minimum with CHECK_AT, as
  // bank_race.roc's (there, so Roc can't make them while compiling).
  transfers(accounts, names, ledger, random, 0, count < CHECK_AT ? count : CHECK_AT);
  const early = checksum(accounts, names);
  transfers(accounts, names, ledger, random, CHECK_AT, count);
  const verdict = early === CHECKSUM_AT ? "as expected" : "not " + CHECKSUM_AT;
  console.log("checksum after " + CHECK_AT + " transfers " + early + ", " + verdict);
  console.log("audits " + ledger.audits + ", unbalanced " + ledger.unbalanced);
  console.log("made " + count + " transfers, final checksum " + checksum(accounts, names));
}
