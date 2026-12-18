// refused: type: `f` can reach its end, which gives `undefined`, and its result is i32: end each way with a `return` (line 5, column 1)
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
