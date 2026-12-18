// One trap: an i64's `+=` past 2^53 - 1 ends the program, after the near
// miss beside it. A trap can't be caught (kava/LANGUAGE.md, 2.4; general
// policy).
function grow(total     , by     )      {
  let sum      = total;
  sum += by;
  return sum;
}

const top      = 9007199254740991;
print_line(`${grow(top - 1, 1)} ${grow(-top, 0)}`);
print_line(`${grow(top, 1)}`);
