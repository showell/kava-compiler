// One trap: an i32's `++` past its range ends the program, after the near miss
// beside it. A trap can't be caught (kava/LANGUAGE.md, 2.4; general policy).
function count(from     , steps     )      {
  let n      = from;
  for (let i      = 0; i < steps; i++) n++;
  return n;
}

const most      = 2147483647;
print_line(`${count(most - 3, 3)}`);
print_line(`${count(most - 3, 4)}`);
