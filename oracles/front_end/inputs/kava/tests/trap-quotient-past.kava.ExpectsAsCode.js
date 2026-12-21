// One trap: `divTrunc`'s one overflow, -2^31 by -1 ends the program, after the near miss
// beside it. A trap can't be caught (kava/LANGUAGE.md, 2.4; general policy).
function quotient(a     , b     )      {
  return div_trunc(a, b);
}
function longQuotient(a     , b     )      {
  return div_trunc(a, b);
}

const least      = -2147483648;
print_line(`${longQuotient(9007199254740991, 2)}`);
print_line(`${quotient(least, -1)}`);
