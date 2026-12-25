// bank.kava: benchmark_races/bank/bank_race.js in typed Kava, held by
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

const TRANSFERS: i64 = 110000000;
const COUNT: i64 = 500;
const SEED: i64 = 20261126;
const MULTIPLIER: i64 = 48271;
const MODULUS: i64 = 2147483647;
const MAX_AMOUNT: i64 = 50000;
const AUDIT_EVERY: i64 = 10000;
const CHECK_AT: i64 = 100000;
const CHECKSUM_AT: i64 = 401234543;
const PRIME: i64 = 1000000007;

type Account = { name: string, balance: i64, deposits: i64, withdrawals: i64, declined: i64 };

function fresh_account(name: string, balance: i64): own Account {
  return { name: name, balance: balance, deposits: 0, withdrawals: 0, declined: 0 };
}

function deposit(      account: Account, amount: i64): void {
  account.balance += amount;
  account.deposits += 1;
}

// Whether the money left: false, and a decline counted, when the balance
// is short.
function withdraw(      account: Account, amount: i64): boolean {
  if (amount > account.balance) {
    account.declined += 1;
    return false;
  }
  account.balance -= amount;
  account.withdrawals += 1;
  return true;
}

type Random = { seed: i64 };

type Ledger = { total: i64, audits: i64, unbalanced: i64 };
type Bank = { accounts: Account[], ledger: Ledger, random: Random };

// The generator's next number, drawn from the bank's own.
function drawn(      bank: Bank): i64 {
  bank.random.seed = (bank.random.seed * MULTIPLIER) % MODULUS;
  return bank.random.seed;
}

function opening(i: i64): i64 {
  return 10000 + (i * 7919) % 90000;
}

function audit(     accounts: Account[]): i64 {
  let total: i64 = 0;
  for (const account of accounts) total += account.balance;
  return total;
}

function checksum(     accounts: Account[]): i64 {
  let h: i64 = 0;
  for (const account of accounts) {
    h = (h * 31 + account.balance) % PRIME;
    h = (h * 31 + account.deposits) % PRIME;
    h = (h * 31 + account.withdrawals) % PRIME;
    h = (h * 31 + account.declined) % PRIME;
  }
  return h;
}

// Whether the account at `payer` paid `amount`: its withdraw, found by a walk.
function withdrawn(      bank: Bank, payer: i64, amount: i64): boolean {
  let k: i64 = 0;
  for (const account of bank.accounts) {
    if (k === payer) return withdraw(      account, amount);
    ++k;
  }
  return false;
}

function deposited(      bank: Bank, payee: i64, amount: i64): boolean {
  let k: i64 = 0;
  for (const account of bank.accounts) {
    if (k === payee) {
      deposit(      account, amount);
      return true;
    }
    ++k;
  }
  return false;
}

// The bank after the transfers numbered from + 1 to `to`. An audit follows
// every AUDIT_EVERY-th transfer.
function transfers(    bank: Bank, from: i64, to: i64): own Bank {
  let step: i64 = from;
  while (step < to) {
    const payer: i64 = drawn(      bank) % COUNT;
    const payee: i64 = drawn(      bank) % COUNT;
    const amount: i64 = drawn(      bank) % MAX_AMOUNT + 1;
    if (payer !== payee && withdrawn(      bank, payer, amount)) deposited(      bank, payee, amount);
    step = step + 1;
    if (step % AUDIT_EVERY === 0) {
      bank.ledger.audits += 1;
      if (audit(     bank.accounts) !== bank.ledger.total) bank.ledger.unbalanced += 1;
    }
  }
  return bank;
}

function race() {
      let accounts: Account[] = [];
  let i: i64 = 0;
  while (i < COUNT) {
    accounts.push(fresh_account("acct-" + i, opening(i)));
    i = i + 1;
  }
  const total: i64 = audit(     accounts);
      let bank: Bank = { accounts: accounts, ledger: { total: total, audits: 0, unbalanced: 0 }, random: { seed: SEED } };
  bank = transfers(    bank, 0, CHECK_AT);
  const early: i64 = checksum(     bank.accounts);
  bank = transfers(    bank, CHECK_AT, TRANSFERS);

  print_line(early === CHECKSUM_AT ? "checksum after " + CHECK_AT + " transfers " + early + ", as expected" : "checksum after " + CHECK_AT + " transfers " + early + ", not " + CHECKSUM_AT);
  print_line("audits " + bank.ledger.audits + ", unbalanced " + bank.ledger.unbalanced);
  print_line("made " + TRANSFERS + " transfers, final checksum " + checksum(     bank.accounts));
}

race();
