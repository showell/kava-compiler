// One trap: `toI64` of a number no i64 holds ends the program, after the near miss
// beside it. A trap can't be caught (kava/LANGUAGE.md, 2.4; general policy).
function whole(v        )      {
  return toI64(v);
}

console.log(whole(4096));
console.log(whole(9007199254740992));
