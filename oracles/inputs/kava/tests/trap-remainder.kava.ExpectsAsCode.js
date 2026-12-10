// One trap: `%` by zero ends the program, after the near miss
// beside it. A trap can't be caught (kava/LANGUAGE.md, 2.4; general policy).
function rest(a     , b     )      {
  return a % b;
}

console.log(rest(-7, 3));
console.log(rest(7, 0));
