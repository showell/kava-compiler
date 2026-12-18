// One trap: an i32's product past 2^31 - 1, in typed lets js-x86 keeps as
// integers, its test the low 32 bits sign-extended, after its near miss.
function kept32(x     )      {
  return x;
}
const under      = kept32(46340);
const over      = kept32(46341);
const most      = kept32(2147483647);
print_line(`${under * under} ${most + kept32(0)}`);
print_line(`${over * over}`);
