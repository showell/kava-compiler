// One trap: an i32's multiply past its range ends the program, after the near miss
// beside it. A trap can't be caught (kava/LANGUAGE.md, 2.4; general policy).
function times(a     , b     )      {
  return a * b;
}

console.log(times(46340, 46340));
console.log(times(46341, 46341));
