// refused: `invariant` isn't enforced yet, so a program can't use it (line 17, column 18)
// Contracts that hold: requires, ensures with result and old(x), a loop's
// invariant, a class's invariant, types, a ghost, own and lent. Strip mode
// and a checked build print the same, since nothing here fails.
function withdraw(account                                 , amount     )                                 
                     
                                    
                                                          
                             
{
  return { owner: account.owner, balance: account.balance - amount };
}

function sumTo(n     )                                                         {
  let total = 0;
  let i = 0;
  while (i <= n)                                     {
    total += i;
    i++;
  }
  return total;
}

class Counter {
                            
  constructor(start        ) {
    this.count = start;
  }
  up()         {
    this.count += 1;
    return this.count;
  }
  down()                         {
    this.count -= 1;
  }
}

function push(    xs          , x        )               {
  xs.push(x);
  return xs;
}

function total(     xs          )         {
  let s = 0;
  for (const x of xs) s += x;
  return s;
}

function countEvens(xs          )                                {
  let evens = 0;
                     
  for (const x of xs)               {
    if (x % 2 === 0) evens++;
                 
  }
         
                                                                    
   
  return evens;
}

const account = withdraw({ owner: "ada", balance: 100 }, 30);
print_line(`${account}`);
print_line(`${sumTo(10)} ${sumTo(0)}`);
const c = new Counter(1);
c.up();
c.down();
c.down();
print_line(`${c.up()}`);
let a = [1, 2, 3];
let b = push(    a, 4);
print_line(`${b} ${total(     b)} ${total(b)}`);
print_line(`${countEvens([1, 2, 3, 4, 6])}`);
const half = (x        )                         => x / 2;
print_line(`${half(9)}`);
let limit      = 2147483647;
const name         = "kava", flags            = [true, false];
print_line(`${limit} ${name} ${flags}`);
