// map.kava: the bank race with the original's dictionary, a typed
// `Map<string, Account>` keyed by the account's name (idiom e,
// kava/bank.shale), its names in an array beside it as the original keeps
// them. A transfer looks both accounts up by name, `accounts.get(name)`,
// and changes them where the Map holds them; nothing is owned, as in
// shared.kava. The audit walks the Map's keys as the original walks
// Object.keys.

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

function audit(accounts                      )      {
  let total      = 0;
  for (const name of accounts.keys()) total += accounts.get(name).balance;
  return total;
}

function checksum(accounts                      , names          )      {
  let h      = 0;
  for (const name of names) {
    const account          = accounts.get(name);
    h = (h * 31 + account.balance) % PRIME;
    h = (h * 31 + account.deposits) % PRIME;
    h = (h * 31 + account.withdrawals) % PRIME;
    h = (h * 31 + account.declined) % PRIME;
  }
  return h;
}

function transfers(accounts                      , names          , ledger        , random        , from     , to     )       {
  let step      = from;
  while (step < to) {
    const payer          = accounts.get(names[random.next() % COUNT]);
    const payee          = accounts.get(names[random.next() % COUNT]);
    const amount      = random.next() % MAX_AMOUNT + 1;
    if (payer !== payee && payer.withdraw(amount)) payee.deposit(amount);
    step = step + 1;
    if (step % AUDIT_EVERY === 0) {
      ledger.audits += 1;
      if (audit(accounts) !== ledger.total) ledger.unbalanced += 1;
    }
  }
}

function race() {
  const names           = [];
  const accounts                       = new Map();
  let i      = 0;
  while (i < COUNT) {
    const name         = "acct-" + i;
    names.push(name);
    accounts.set(name, new Account(name, opening(i)));
    i = i + 1;
  }
  const ledger         = { total: audit(accounts), audits: 0, unbalanced: 0 };
  const random         = new Random(SEED);
  transfers(accounts, names, ledger, random, 0, CHECK_AT);
  const early      = checksum(accounts, names);
  transfers(accounts, names, ledger, random, CHECK_AT, TRANSFERS);

  console.log(early === CHECKSUM_AT ? "checksum after " + CHECK_AT + " transfers " + early + ", as expected" : "checksum after " + CHECK_AT + " transfers " + early + ", not " + CHECKSUM_AT);
  console.log("audits " + ledger.audits + ", unbalanced " + ledger.unbalanced);
  console.log("made " + TRANSFERS + " transfers, final checksum " + checksum(accounts, names));
}

race();
