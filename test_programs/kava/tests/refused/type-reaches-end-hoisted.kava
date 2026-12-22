// A function declared last is hoisted, so the `if` before it is the last
// statement that runs, and it can fall through: the near miss of
// hoisted-after-return.kava.
function f(x: i32): i32 {
  if (x > 0) return x;
  function g(): i32 {
    return 0;
  }
}
print_line(`${f(1)}`);
