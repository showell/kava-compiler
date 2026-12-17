// ids.kava: the bank race with accounts by integer id, as values (idiom c,
// kava/bank.shale): an account is a record of scalars, not a
// class; a transfer reads its two accounts out by a walk (copies),
// computes the new records, and writes them back by index. Nothing is
// shared and nothing is changed in place but the owned array's items.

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

function transfers(    accounts           ,       ledger        ,       random        , from     , to     )                {
  let step      = from;
  while (step < to) {
    const payer      = random.next() % COUNT;
    const payee      = random.next() % COUNT;
    const amount      = random.next() % MAX_AMOUNT + 1;
    if (payer !== payee) {
      // Copies of the two accounts, by one walk: an item read
      // `accounts[k]` isn't proved yet, and a helper would take `lent
      // accounts`, whose checked view is too slow to call per transfer.
      let payerAccount          = { balance: 0, deposits: 0, withdrawals: 0, declined: 0 };
      let payeeAccount          = { balance: 0, deposits: 0, withdrawals: 0, declined: 0 };
      let k      = 0;
      for (const a of accounts) {
        if (k === payer) payerAccount = { balance: a.balance, deposits: a.deposits, withdrawals: a.withdrawals, declined: a.declined };
        if (k === payee) payeeAccount = { balance: a.balance, deposits: a.deposits, withdrawals: a.withdrawals, declined: a.declined };
        k++;
      }
      if (amount > payerAccount.balance) {
        accounts[payer] = { balance: payerAccount.balance, deposits: payerAccount.deposits, withdrawals: payerAccount.withdrawals, declined: payerAccount.declined + 1 };
      } else {
        accounts[payer] = { balance: payerAccount.balance - amount, deposits: payerAccount.deposits, withdrawals: payerAccount.withdrawals + 1, declined: payerAccount.declined };
        accounts[payee] = { balance: payeeAccount.balance + amount, deposits: payeeAccount.deposits + 1, withdrawals: payeeAccount.withdrawals, declined: payeeAccount.declined };
      }
    }
    step = step + 1;
    if (step % AUDIT_EVERY === 0) {
      ledger.audits += 1;
      if (audit(     accounts) !== ledger.total) ledger.unbalanced += 1;
    }
  }
  return accounts;
}

function race() {
      let accounts            = [];
  let i      = 0;
  while (i < COUNT) {
    accounts.push({ balance: opening(i), deposits: 0, withdrawals: 0, declined: 0 });
    i = i + 1;
  }
      let ledger         = { total: audit(     accounts), audits: 0, unbalanced: 0 };
      let random         = new Random(SEED);
  accounts = transfers(    accounts,       ledger,       random, 0, CHECK_AT);
  const early      = checksum(     accounts);
  accounts = transfers(    accounts,       ledger,       random, CHECK_AT, TRANSFERS);

  console.log(early === CHECKSUM_AT ? "checksum after " + CHECK_AT + " transfers " + early + ", as expected" : "checksum after " + CHECK_AT + " transfers " + early + ", not " + CHECKSUM_AT);
  console.log("audits " + ledger.audits + ", unbalanced " + ledger.unbalanced);
  console.log("made " + TRANSFERS + " transfers, final checksum " + checksum(     accounts));
}

race();
