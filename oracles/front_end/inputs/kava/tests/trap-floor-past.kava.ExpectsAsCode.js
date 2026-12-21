// One trap: `divFloor`'s one overflow, -2^31 by -1, ends the program, after
// the near misses beside it: one inside the range on either side. A trap
// can't be caught (kava/LANGUAGE.md, 2.4; general policy).
function floor32(a     , b     )      {
  return div_floor(a, b);
}

const least      = -2147483648;
print_line(`${floor32(least + 1, -1)} ${floor32(least, 1)}`);
print_line(`${floor32(least, -1)}`);
