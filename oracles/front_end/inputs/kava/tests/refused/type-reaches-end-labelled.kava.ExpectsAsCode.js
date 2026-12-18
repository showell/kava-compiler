// refused: type: `f` can reach its end, which gives `undefined`, and its result is i64: end each way with a `return` (line 5, column 1)
// A labelled block whose last statement is a `return` still ends where a
// `break` to its label leaves it, and the function's end is reached: the
// near miss of kava/tests/labelled-return.kava.
function f(c         )      {
  out: {
    if (c) break out;
    return 1;
  }
}
print_line(`${f(false)}`);
