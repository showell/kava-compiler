// Contracts that hold: requires, ensures with result and old(x), a loop's
// invariant, a class's invariant, types, a ghost, own and lent. Strip mode
// and a checked build print the same, since nothing here fails.
function withdraw(account: { owner: string, balance: i64 }, amount: i64): { owner: string, balance: i64 }
                     
                                    
                                                          
                             
{
  return { owner: account.owner, balance: account.balance - amount };
}

function sumTo(n: i32): i32                                                    {
  let total = 0;
  let i = 0;
  while (i <= n)                                     {
    total += i;
    ++i;
  }
  return total;
}

class Counter {
                            
  constructor(start: number) {
    this.count = start;
  }
  up(): number {
    this.count += 1;
    return this.count;
  }
  down()                         {
    this.count -= 1;
  }
}

function push(    xs: number[], x: number): own number[] {
  xs.push(x);
  return xs;
}

function total(     xs: number[]): number {
  let s = 0;
  for (const x of xs) s += x;
  return s;
}

function countEvens(xs: number[]): number                        {
  let evens = 0;
                     
  for (const x of xs)               {
    if (x % 2 === 0) ++evens;
                 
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
const half = (x: number): number                 => x / 2;
print_line(`${half(9)}`);
let limit: i32 = 2147483647;
const name: string = "kava", flags: boolean[] = [true, false];
print_line(`${limit} ${name} ${flags}`);
