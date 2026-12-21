// Classes typed: declared fields, `this` typed in methods, `new` giving the
// class (a subclass's instance fits its parent's place), methods called on
// a known receiver held to their parameters, and an integer field's trap,
// which ends the program.
class Account {
                     
                   
  constructor(owner        , balance     ) {
    this.owner = owner;
    this.balance = balance;
  }
  deposit(amount     )      {
    this.balance += amount;
    return this.balance;
  }
  describe()         {
    return this.owner + " has " + this.balance;
  }
}

class Savings extends Account {
                     
  constructor(owner        , balance     ) {
    super(owner, balance);
  }
  interest()         {
    return to_number(this.balance) * this.rate;
  }
}

function total(accounts           )      {
  let sum      = 0;
  for (const account of accounts) sum += account.balance;
  return sum;
}

const ada          = new Account("ada", 100);
const bob          = new Savings("bob", 40);
ada.deposit(5);
print_line(`${ada.describe()} ${bob.describe()} ${bob.interest()}`);
const all            = [ada, bob];
print_line(`${total(all)}`);
print_line(`${ada.deposit(9007199254740991)}`);
