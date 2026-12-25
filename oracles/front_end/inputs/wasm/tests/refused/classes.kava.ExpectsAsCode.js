// Classes: instances of a known shape, a constructor setting fields from its parameters and literals, methods called directly, `this` read and
// written, a method's boolean and number results, instances through
// functions and in variables, and more fields than an object's first
// entries hold.

class Account {
                    
                   
                    
                       
                    
                        

  constructor(name: string, balance: i32) {
    this.name = name;
    this.balance = balance;
    this.deposits = 0;
    this.withdrawals = 0;
    this.declined = 0;
    this.open = true;
  }

  deposit(amount: i32): void {
    this.balance += amount;
    this.deposits += 1;
  }

  withdraw(amount: i32): boolean {
    if (amount > this.balance) {
      this.declined += 1;
      return false;
    }
    this.balance -= amount;
    this.withdrawals += 1;
    return true;
  }

  label(): string {
    return this.name + ": " + this.balance;
  }
}

class Counter {
                 

  constructor(start: i64) {
    this.count = start;
  }

  next(): i64 {
    this.count = (this.count * 48271) % 2147483647;
    return this.count;
  }
}

function moved(from: Account, to: Account, amount: i32): boolean {
  if (from !== to && from.withdraw(amount)) {
    to.deposit(amount);
    return true;
  }
  return false;
}

function main() {
  const a: Account = new Account("alice", 100);
  const b: Account = new Account("bob", 5);
  print_line(`${a.label()} ${b.label()}`);
  print_line(`${moved(a, b, 30)} ${moved(b, a, 500)} ${moved(a, a, 1)}`);
  print_line(`${a.label()} ${b.label()}`);
  print_line(`${a.deposits} ${a.withdrawals} ${a.declined} ${b.deposits} ${b.declined} ${a.open}`);
  const c: Counter = new Counter(7);
  let total: i64 = 0;
  for (let i: i32 = 0; i < 5; ++i) total = (total + c.next()) % 1000003;
  print_line(`${c.count} ${total}`);
  print_line(`${a === b} ${a === a}`);
}

main();
