// One trap: an i64's sum one past 2^53 - 1, in typed lets js-x86 keeps as
// integers (x86/INTEGERS.md, §3), after its near miss.
function kept(x     )      {
  return x;
}
const top      = kept(9007199254740991);
const one      = kept(1);
print_line(`${top + kept(0)}`);
print_line(`${top + one}`);
