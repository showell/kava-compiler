// One trap: an i32's negation of -2^31 ends the program, after the near miss
// beside it. A trap can't be caught (kava/LANGUAGE.md, 2.4; general policy).
function negated(a     )      {
  return -a;
}

print_line(`${negated(2147483647)}`);
print_line(`${negated(-2147483648)}`);
