// One trap: `toI64` of a number no i64 holds ends the program, after the near miss
// beside it. A trap can't be caught (kava/LANGUAGE.md, 2.4; general policy).
function whole(v: number): i64 {
  return to_i64(v);
}

print_line(`${whole(4096)}`);
print_line(`${whole(9007199254740992)}`);
