// One trap: an i64's difference one below -(2^53 - 1), in typed lets
// js-x86 keeps as integers, after its near miss.
function kept(x     )      {
  return x;
}
const bottom      = kept(-9007199254740991);
const one      = kept(1);
console.log(bottom - kept(0));
console.log(bottom - one);
