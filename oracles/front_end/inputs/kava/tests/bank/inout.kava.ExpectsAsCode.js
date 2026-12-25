// inout.kava: the bank race with the transfers a procedure (idiom b',
// kava/bank.shale): the accounts, ledger and generator are owned
// by `race` and lent for change (`inout`); the transfer's two accounts are
// changed by two walks, never held at once.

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

function deposit(inout account: Account, amount: i64): void {
  account.balance += amount;
  account.deposits += 1;
}

// Whether the money left: false, and a decline counted, when the balance
// is short.
function withdraw(inout account: Account, amount: i64): boolean {
  if (amount > account.balance) {
    account.declined += 1;
    return false;
  }
  account.balance -= amount;
  account.withdrawals += 1;
  return true;
}

type Random = { seed: i64 };

function next(inout random: Random): i64 {
  random.seed = (random.seed * MULTIPLIER) % MODULUS;
  return random.seed;
}

type Ledger = { total: i64, audits: i64, unbalanced: i64 };

function opening(i: i64): i64 {
  return 10000 + (i * 7919) % 90000;
}

function audit(lent accounts: Account[]): i64 {
  let total: i64 = 0;
  for (const account of accounts) total += account.balance;
  return total;
}

function checksum(lent accounts: Account[]): i64 {
  let h: i64 = 0;
  for (const account of accounts) {
    h = (h * 31 + account.balance) % PRIME;
    h = (h * 31 + account.deposits) % PRIME;
    h = (h * 31 + account.withdrawals) % PRIME;
    h = (h * 31 + account.declined) % PRIME;
  }
  return h;
}

function withdrawn(inout accounts: Account[], payer: i64, amount: i64): boolean {
  let k: i64 = 0;
  for (const account of accounts) {
    if (k === payer) return withdraw(inout account, amount);
    ++k;
  }
  return false;
}

function deposited(inout accounts: Account[], payee: i64, amount: i64): void {
  let k: i64 = 0;
  for (const account of accounts) {
    if (k === payee) deposit(inout account, amount);
    ++k;
  }
}

function transfers(inout accounts: Account[], inout ledger: Ledger, inout random: Random, from: i64, to: i64): void {
  let step: i64 = from;
  while (step < to) {
    const payer: i64 = next(inout random) % COUNT;
    const payee: i64 = next(inout random) % COUNT;
    const amount: i64 = next(inout random) % MAX_AMOUNT + 1;
    if (payer !== payee && withdrawn(inout accounts, payer, amount)) deposited(inout accounts, payee, amount);
    step = step + 1;
    if (step % AUDIT_EVERY === 0) {
      ledger.audits += 1;
      if (audit(lent accounts) !== ledger.total) ledger.unbalanced += 1;
    }
  }
}

function race() {
  own let accounts: Account[] = [];
  let i: i64 = 0;
  while (i < COUNT) {
    accounts.push(fresh_account("acct-" + i, opening(i)));
    i = i + 1;
  }
  own let ledger: Ledger = { total: audit(lent accounts), audits: 0, unbalanced: 0 };
  own let random: Random = { seed: SEED };
  transfers(inout accounts, inout ledger, inout random, 0, CHECK_AT);
  const early: i64 = checksum(lent accounts);
  transfers(inout accounts, inout ledger, inout random, CHECK_AT, TRANSFERS);

  print_line(early === CHECKSUM_AT ? "checksum after " + CHECK_AT + " transfers " + early + ", as expected" : "checksum after " + CHECK_AT + " transfers " + early + ", not " + CHECKSUM_AT);
  print_line("audits " + ledger.audits + ", unbalanced " + ledger.unbalanced);
  print_line("made " + TRANSFERS + " transfers, final checksum " + checksum(lent accounts));
}

race();
