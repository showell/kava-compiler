// One trap: `divTrunc` by zero ends the program, after the near miss
// beside it. A trap can't be caught (kava/LANGUAGE.md, 2.4; general policy).
function quotient(a     , b     )      {
  return divTrunc(a, b);
}

print_line(`${quotient(-7, 2)}`);
print_line(`${quotient(7, 0)}`);
