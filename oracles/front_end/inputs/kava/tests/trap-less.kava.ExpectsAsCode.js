// One trap: an i64's subtract past -(2^53 - 1) ends the program, after the near miss
// beside it. A trap can't be caught (kava/LANGUAGE.md, 2.4; general policy).
function less(a     , b     )      {
  return a - b;
}

const safest      = 9007199254740991;
print_line(`${less(-safest + 1, 1)}`);
print_line(`${less(-safest, 1)}`);
