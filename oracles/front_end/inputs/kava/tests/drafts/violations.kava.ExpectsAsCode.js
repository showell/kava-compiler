// Each kind of violation a checked build throws, caught and printed, so
// node's output holds each message exactly. In strip mode nothing is
// checked, so each call runs on and prints what it made.
function attempt(what, run) {
  try {
    print_line(`${what} gave ${run()}`);
  } catch (e) {
    print_line(`${what} threw: ${e.message}`);
  }
}

function withdraw(balance: number, amount: number): number
                     
                     
                                          
{
  if (amount > 50) return balance - amount + 1;
  return balance - amount;
}

function steps(n: number): number {
  let i = 0;
  while (i < n)                 {
    ++i;
  }
  return i;
}

class Account {
                              
  constructor(balance) {
    this.balance = balance;
  }
  debit(amount) {
    this.balance -= amount;
    return this.balance;
  }
}

function half(n: i32): i32 {
  return n / 2;
}

function named(who: { first: string, last: string }): string {
  return who.first + " " + who.last;
}

attempt("requires", () => withdraw(10, -1));
attempt("ensures", () => withdraw(10, 20));
attempt("old", () => withdraw(100, 60));
attempt("passes", () => withdraw(100, 40));
attempt("loop invariant", () => steps(5));
attempt("class invariant", () => new Account(5).debit(9));
attempt("constructor invariant", () => new Account(-1).balance);
attempt("i32 parameter", () => half(2147483648));
attempt("i32 result", () => half(7));
attempt("number parameter", () => withdraw("10", 5));
attempt("record shape", () => named({ first: "Ada", last: "Lovelace", born: 1815 }));
attempt("record field", () => named({ first: "Ada", last: 7 }));
attempt("declared type", () => {
  const big: i32 = 1099511627776;
  return big;
});
