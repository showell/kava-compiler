// One trap: `%` by zero ends the program, after the near miss
// beside it. A trap can't be caught (kava/LANGUAGE.md, 2.4; general policy).
function rest(a: i32, b: i32): i32 {
  return a % b;
}

print_line(`${rest(-7, 3)}`);
print_line(`${rest(7, 0)}`);
