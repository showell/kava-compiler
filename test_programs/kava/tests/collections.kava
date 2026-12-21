// Arrays and records proved: a fresh literal fits its type, a store into a
// typed array is held to its item type, `for...of` gives the item type, a
// record's fields are read and written by their types, and an integer
// field's arithmetic traps as a typed name's does, ending the program.
function total(xs: number[]): number {
  let sum: number = 0;
  for (const x of xs) sum += x;
  return sum;
}

function evens(n: i32): i32[] {
  const out: i32[] = [];
  for (let i: i32 = 0; i < n; i += 2) out.push(i);
  return out;
}

function withdraw(account: { owner: string, balance: i64 }, amount: i64): { owner: string, balance: i64 } {
  return { owner: account.owner, balance: account.balance - amount };
}

function deposit(account: { owner: string, balance: i64 }, amount: i64): void {
  account.balance += amount;
}

function names(people: { first: string, last: string }[]): string[] {
  const out: string[] = [];
  for (const who of people) out.push(who.first + " " + who.last);
  return out;
}

const xs: number[] = [1.5, 2, 3];
xs.push(4);
xs[0] = 0.5;
print_line(`${total(xs)} ${xs.length} ${xs.includes(2)} ${xs.index_of(3)} ${xs.join("-")}`);
print_line(evens(9).join(","));
const account: { owner: string, balance: i64 } = { owner: "ada", balance: 100 };
print_line(`${withdraw(account, 30).owner} ${withdraw(account, 30).balance}`);
deposit(account, 5);
print_line(`${account.balance}`);
print_line(names([{ first: "Ada", last: "Lovelace" }, { first: "Alan", last: "Turing" }]).join(","));
deposit(account, 9007199254740991);
print_line(`${account.balance}`);
