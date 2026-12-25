// One trap: `divTrunc` by zero ends the program, after the near miss
// beside it. A trap can't be caught (kava/LANGUAGE.md, 2.4; general policy).
function quotient(a: i32, b: i32): i32 {
  return div_trunc(a, b);
}

print_line(`${quotient(-7, 2)}`);
print_line(`${quotient(7, 0)}`);
