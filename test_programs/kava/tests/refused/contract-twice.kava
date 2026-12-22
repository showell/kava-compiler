// Two declarations of `byte` in one scope: kava can't say which one a call
// reaches, so the contract is refused rather than found by its name.
function byte(b: i32): i32 requires 0 <= b && b <= 255 {
  return b;
}

function byte(b: i32): i32 {
  return b;
}

print_line(`${byte(7)}`);
