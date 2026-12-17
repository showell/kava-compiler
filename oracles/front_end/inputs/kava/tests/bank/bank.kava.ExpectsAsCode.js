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

const TRANSFERS      = 110000000;
const COUNT      = 500;
const SEED      = 20261126;
const MULTIPLIER      = 48271;
const MODULUS      = 2147483647;
const MAX_AMOUNT      = 50000;
const AUDIT_EVERY      = 10000;
const CHECK_AT      = 100000;
const CHECKSUM_AT      = 401234543;
const PRIME      = 1000000007;

class Account {
                    
                   
                    
                       
                    

  constructor(name        , balance     ) {
    this.name = name;
    this.balance = balance;
  }

  deposit(amount     )       {
    this.balance += amount;
    this.deposits += 1;
  }

  // Whether the money left: false, and a decline counted, when the balance
  // is short.
  withdraw(amount     )          {
    if (amount > this.balance) {
      this.declined += 1;
      return false;
    }
    this.balance -= amount;
    this.withdrawals += 1;
    return true;
  }
}

class Random {
                

  constructor(seed     ) {
    this.seed = seed;
  }

  next()      {
    this.seed = (this.seed * MULTIPLIER) % MODULUS;
    return this.seed;
  }
}

                                                           
                                                                    

function opening(i     )      {
  return 10000 + (i * 7919) % 90000;
}

function audit(     accounts           )      {
  let total      = 0;
  for (const account of accounts) total += account.balance;
  return total;
}

function checksum(     accounts           )      {
  let h      = 0;
  for (const account of accounts) {
    h = (h * 31 + account.balance) % PRIME;
    h = (h * 31 + account.deposits) % PRIME;
    h = (h * 31 + account.withdrawals) % PRIME;
    h = (h * 31 + account.declined) % PRIME;
  }
  return h;
}

// Whether the account at `payer` paid `amount`: its withdraw, found by a walk.
function withdrawn(      bank      , payer     , amount     )          {
  let k      = 0;
  for (const account of bank.accounts) {
    if (k === payer) return account.withdraw(amount);
    k++;
  }
  return false;
}

function deposited(      bank      , payee     , amount     )          {
  let k      = 0;
  for (const account of bank.accounts) {
    if (k === payee) {
      account.deposit(amount);
      return true;
    }
    k++;
  }
  return false;
}

// The bank after the transfers numbered from + 1 to `to`. An audit follows
// every AUDIT_EVERY-th transfer.
function transfers(    bank      , from     , to     )           {
  let step      = from;
  while (step < to) {
    const payer      = bank.random.next() % COUNT;
    const payee      = bank.random.next() % COUNT;
    const amount      = bank.random.next() % MAX_AMOUNT + 1;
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
      let accounts            = [];
  let i      = 0;
  while (i < COUNT) {
    accounts.push(new Account("acct-" + i, opening(i)));
    i = i + 1;
  }
  const total      = audit(     accounts);
      let bank       = { accounts: accounts, ledger: { total: total, audits: 0, unbalanced: 0 }, random: new Random(SEED) };
  bank = transfers(    bank, 0, CHECK_AT);
  const early      = checksum(     bank.accounts);
  bank = transfers(    bank, CHECK_AT, TRANSFERS);

  console.log(early === CHECKSUM_AT ? "checksum after " + CHECK_AT + " transfers " + early + ", as expected" : "checksum after " + CHECK_AT + " transfers " + early + ", not " + CHECKSUM_AT);
  console.log("audits " + bank.ledger.audits + ", unbalanced " + bank.ledger.unbalanced);
  console.log("made " + TRANSFERS + " transfers, final checksum " + checksum(     bank.accounts));
}

race();
