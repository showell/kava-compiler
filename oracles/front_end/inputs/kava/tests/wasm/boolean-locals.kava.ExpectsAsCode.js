// Booleans held in variables: a flag set in a loop, `!`, `&&` and `||` of
// booleans, `===` and `!==` between them, and printing them.
let done          = false;
let n      = 0;
while (!done) {
  ++n;
  if (n * n > 50) done = true;
}
print_line(`${done} ${n}`);
let seen          = false;
for (let i      = 0; i < 10; ++i) {
  if (i === 7) seen = true;
}
print_line(`${seen} ${!seen} ${!!seen}`);
const yes          = 1 < 2;
const no          = 2 < 1;
print_line(`${yes && no} ${yes || no} ${no || no} ${yes && yes}`);
print_line(`${yes === no} ${yes !== no} ${yes === true} ${no === false}`);
let flip          = true;
for (let i      = 0; i < 5; ++i) {
  flip = !flip;
}
print_line(`${flip}`);
let both          = yes;
both = both && !no;
print_line(`${both}`);
if (seen && done) print_line("both set");
