// One trap: an i64 record field's `+=` past 2^53 - 1 ends the program, after the near miss
// beside it. A trap can't be caught (kava/LANGUAGE.md, 2.4; general policy).
function credit(account                                 , amount     )       {
  account.balance += amount;
}

const account                                  = { owner: "ada", balance: 0 };
credit(account, 9007199254740991);
console.log(account.balance);
credit(account, 1);
console.log(account.balance);
