// A function declared last is hoisted, so the `if` before it is the last
// statement that runs, and it can fall through: the near miss of
// hoisted-after-return.kava.
function f(x     )      {
  if (x > 0) return x;
  function g()      {
    return 0;
  }
}
print_line(`${f(1)}`);
