// One trap: a chain whose doubles would round, (2^53 - 2) + 1 + 1, traps at
// its second `+`, after the first one's answer, 2^53 - 1.
function kept(x     )      {
  return x;
}
const near      = kept(9007199254740990);
const one      = kept(1);
let sum      = near + one;
print_line(`${sum}`);
sum = near + one + one;
print_line(`${sum}`);
