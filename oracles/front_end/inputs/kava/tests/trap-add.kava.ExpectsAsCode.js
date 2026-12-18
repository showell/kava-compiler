// One trap: an i32's add past its range ends the program, after the near miss
// beside it. A trap can't be caught (kava/LANGUAGE.md, 2.4; general policy).
function add(a     , b     )      {
  return a + b;
}

const most      = 2147483647;
print_line(`${add(most - 1, 1)}`);
print_line(`${add(most, 1)}`);
