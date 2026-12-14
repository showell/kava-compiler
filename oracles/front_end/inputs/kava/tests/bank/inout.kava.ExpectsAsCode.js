// inout.kava: the bank race with the transfers a procedure (idiom b',
// kava/bank.shale): the accounts, ledger and generator are owned
// by `race` and lent for change (`inout`); the transfer's two accounts are
// changed by two walks, never held at once.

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

function withdrawn(      accounts           , payer     , amount     )          {
  let k      = 0;
  for (const account of accounts) {
    if (k === payer) return account.withdraw(amount);
    k++;
  }
  return false;
}

function deposit(      accounts           , payee     , amount     )       {
  let k      = 0;
  for (const account of accounts) {
    if (k === payee) account.deposit(amount);
    k++;
  }
}

function transfers(      accounts           ,       ledger        ,       random        , from     , to     )       {
  let step      = from;
  while (step < to) {
    const payer      = random.next() % COUNT;
    const payee      = random.next() % COUNT;
    const amount      = random.next() % MAX_AMOUNT + 1;
    if (payer !== payee && withdrawn(      accounts, payer, amount)) deposit(      accounts, payee, amount);
    step = step + 1;
    if (step % AUDIT_EVERY === 0) {
      ledger.audits += 1;
      if (audit(     accounts) !== ledger.total) ledger.unbalanced += 1;
    }
  }
}

function race() {
      let accounts            = [];
  let i      = 0;
  while (i < COUNT) {
    accounts.push(new Account("acct-" + i, opening(i)));
    i = i + 1;
  }
      let ledger         = { total: audit(     accounts), audits: 0, unbalanced: 0 };
      let random         = new Random(SEED);
  transfers(      accounts,       ledger,       random, 0, CHECK_AT);
  const early      = checksum(     accounts);
  transfers(      accounts,       ledger,       random, CHECK_AT, TRANSFERS);

  console.log(early === CHECKSUM_AT ? "checksum after " + CHECK_AT + " transfers " + early + ", as expected" : "checksum after " + CHECK_AT + " transfers " + early + ", not " + CHECKSUM_AT);
  console.log("audits " + ledger.audits + ", unbalanced " + ledger.unbalanced);
  console.log("made " + TRANSFERS + " transfers, final checksum " + checksum(     accounts));
}

race();
