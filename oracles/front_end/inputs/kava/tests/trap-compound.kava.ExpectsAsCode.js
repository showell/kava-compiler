// One trap: an i32's `+=` past its range ends the program, after the near miss
// beside it. A trap can't be caught (kava/LANGUAGE.md, 2.4; general policy).
function grow(total     , by     )      {
  let sum      = total;
  sum += by;
  return sum;
}

const least      = -2147483648;
console.log(grow(least, 0));
console.log(grow(least, -1));
