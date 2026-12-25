// The bank's transfer by idiom a (kava/bank.shale): take both
// accounts out of the owned array, change them, put them back. The
// ownership rules' own fix for keeping an item is `take`, but the type
// rules know no `take` on a typed array, so a typed program can't move an
// item out at all.
class Account {
                   
  constructor(balance: i64) {
    this.balance = balance;
  }
}

    let accounts: Account[] = [new Account(5), new Account(7)];
    let payee: Account = accounts.take(1);
    let payer: Account = accounts.take(0);
payer.balance -= 2;
payee.balance += 2;
accounts.push(    payer);
accounts.push(    payee);
