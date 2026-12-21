// refused: type: `take` on a Account[] isn't among the methods the type rules know: use `push`, `pop`, `includes`, `index_of`, `join`, `slice` or `filter`, or a loop (line 15, column 39)
// The bank's transfer by idiom a (kava/bank.shale): take both
// accounts out of the owned array, change them, put them back. The
// ownership rules' own fix for keeping an item is `take`, but the type
// rules know no `take` on a typed array, so a typed program can't move an
// item out at all.
class Account {
                   
  constructor(balance     ) {
    this.balance = balance;
  }
}

    let accounts            = [new Account(5), new Account(7)];
    let payee          = accounts.take(1);
    let payer          = accounts.take(0);
payer.balance -= 2;
payee.balance += 2;
accounts.push(    payer);
accounts.push(    payee);
