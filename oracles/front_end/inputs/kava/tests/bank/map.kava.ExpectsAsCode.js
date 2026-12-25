// map.kava: the bank race with the original's dictionary, a typed
// `Map<string, Account>` keyed by the account's name (idiom e,
// kava/bank.shale), its names in an array beside it as the original keeps
// them. A transfer looks both accounts up by name, `accounts.get(name)`,
// and changes them where the Map holds them; nothing is owned, as in
// shared.kava. The audit walks the Map's keys as the original walks
// Object.keys.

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

function fresh_account(name: string, balance: i64): Account {
  return { name: name, balance: balance, deposits: 0, withdrawals: 0, declined: 0 };
}

function deposit(account: Account, amount: i64): void {
  account.balance += amount;
  account.deposits += 1;
}

// Whether the money left: false, and a decline counted, when the balance
// is short.
function withdraw(account: Account, amount: i64): boolean {
  if (amount > account.balance) {
    account.declined += 1;
    return false;
  }
  account.balance -= amount;
  account.withdrawals += 1;
  return true;
}

type Random = { seed: i64 };

function next(random: Random): i64 {
  random.seed = (random.seed * MULTIPLIER) % MODULUS;
  return random.seed;
}

type Ledger = { total: i64, audits: i64, unbalanced: i64 };

function opening(i: i64): i64 {
  return 10000 + (i * 7919) % 90000;
}

function audit(accounts: Map<string, Account>): i64 {
  let total: i64 = 0;
  for (const name of accounts.keys()) total += accounts.get(name).balance;
  return total;
}

function checksum(accounts: Map<string, Account>, names: string[]): i64 {
  let h: i64 = 0;
  for (const name of names) {
    const account: Account = accounts.get(name);
    h = (h * 31 + account.balance) % PRIME;
    h = (h * 31 + account.deposits) % PRIME;
    h = (h * 31 + account.withdrawals) % PRIME;
    h = (h * 31 + account.declined) % PRIME;
  }
  return h;
}

function transfers(accounts: Map<string, Account>, names: string[], ledger: Ledger, random: Random, from: i64, to: i64): void {
  let step: i64 = from;
  while (step < to) {
    const payer: Account = accounts.get(names[next(random) % COUNT]);
    const payee: Account = accounts.get(names[next(random) % COUNT]);
    const amount: i64 = next(random) % MAX_AMOUNT + 1;
    if (payer !== payee && withdraw(payer, amount)) deposit(payee, amount);
    step = step + 1;
    if (step % AUDIT_EVERY === 0) {
      ledger.audits += 1;
      if (audit(accounts) !== ledger.total) ledger.unbalanced += 1;
    }
  }
}

function race() {
  const names: string[] = [];
  const accounts: Map<string, Account> = new Map();
  let i: i64 = 0;
  while (i < COUNT) {
    const name: string = "acct-" + i;
    names.push(name);
    accounts.set(name, fresh_account(name, opening(i)));
    i = i + 1;
  }
  const ledger: Ledger = { total: audit(accounts), audits: 0, unbalanced: 0 };
  const random: Random = { seed: SEED };
  transfers(accounts, names, ledger, random, 0, CHECK_AT);
  const early: i64 = checksum(accounts, names);
  transfers(accounts, names, ledger, random, CHECK_AT, TRANSFERS);

  print_line(early === CHECKSUM_AT ? "checksum after " + CHECK_AT + " transfers " + early + ", as expected" : "checksum after " + CHECK_AT + " transfers " + early + ", not " + CHECKSUM_AT);
  print_line("audits " + ledger.audits + ", unbalanced " + ledger.unbalanced);
  print_line("made " + TRANSFERS + " transfers, final checksum " + checksum(accounts, names));
}

race();
