// Booleans held in variables: a flag set in a loop, `!`, `&&` and `||` of
// booleans, `===` and `!==` between them, and printing them.
let done: boolean = false;
let n: i32 = 0;
while (!done) {
  ++n;
  if (n * n > 50) done = true;
}
print_line(`${done} ${n}`);
let seen: boolean = false;
for (let i: i32 = 0; i < 10; ++i) {
  if (i === 7) seen = true;
}
print_line(`${seen} ${!seen} ${!!seen}`);
const yes: boolean = 1 < 2;
const no: boolean = 2 < 1;
print_line(`${yes && no} ${yes || no} ${no || no} ${yes && yes}`);
print_line(`${yes === no} ${yes !== no} ${yes === true} ${no === false}`);
let flip: boolean = true;
for (let i: i32 = 0; i < 5; ++i) {
  flip = !flip;
}
print_line(`${flip}`);
let both: boolean = yes;
both = both && !no;
print_line(`${both}`);
if (seen && done) print_line("both set");
