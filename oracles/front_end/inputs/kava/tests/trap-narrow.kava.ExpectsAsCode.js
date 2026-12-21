// One trap: `toI32` of an i64 no i32 holds ends the program, after the near miss
// beside it. A trap can't be caught (kava/LANGUAGE.md, 2.4; general policy).
function narrow(v     )      {
  return to_i32(v);
}

print_line(`${narrow(to_i64(-2147483648))}`);
print_line(`${narrow(to_i64(2147483647) + 1)}`);
