// Arrays and records proved: a fresh literal fits its type, a store into a
// typed array is held to its item type, `for...of` gives the item type, a
// record's fields are read and written by their types, and an integer
// field's arithmetic traps as a typed name's does, ending the program.
function total(xs          )         {
  let sum         = 0;
  for (const x of xs) sum += x;
  return sum;
}

function evens(n     )        {
  const out        = [];
  for (let i      = 0; i < n; i += 2) out.push(i);
  return out;
}

function withdraw(account                                 , amount     )                                  {
  return { owner: account.owner, balance: account.balance - amount };
}

function deposit(account                                 , amount     )       {
  account.balance += amount;
}

function names(people                                   )           {
  const out           = [];
  for (const who of people) out.push(who.first + " " + who.last);
  return out;
}

const xs           = [1.5, 2, 3];
xs.push(4);
xs[0] = 0.5;
console.log(total(xs), xs.length, xs.includes(2), xs.indexOf(3), xs.join("-"));
console.log(evens(9));
const account                                  = { owner: "ada", balance: 100 };
console.log(withdraw(account, 30));
deposit(account, 5);
console.log(account.balance);
console.log(names([{ first: "Ada", last: "Lovelace" }, { first: "Alan", last: "Turing" }]));
deposit(account, 9007199254740991);
console.log(account.balance);
