// One trap: `divTrunc` by zero ends the program, after the near miss
// beside it. A trap can't be caught (kava/LANGUAGE.md, 2.4; general policy).
function quotient(a, b) {
  return Math.trunc((a) / ( b));
}

console.log(`${quotient(-7, 2)}`);
console.log(`${quotient(7, 0)}`);
