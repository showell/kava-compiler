// One trap: an i64's difference one below -(2^53 - 1), in typed lets
// js-x86 keeps as integers, after its near miss.
function kept(x     )      {
  return x;
}
const bottom      = kept(-9007199254740991);
const one      = kept(1);
print_line(`${bottom - kept(0)}`);
print_line(`${bottom - one}`);
