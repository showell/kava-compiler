// One trap: an i32's negation of -2^31 ends the program, after the near miss
// beside it. A trap can't be caught (kava/LANGUAGE.md, 2.4; general policy).
function negated(a     )      {
  return -a;
}

console.log(negated(2147483647));
console.log(negated(-2147483648));
