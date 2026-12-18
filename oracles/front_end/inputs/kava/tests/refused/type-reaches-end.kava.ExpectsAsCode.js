// refused: type: `f` can reach its end, which gives `undefined`, and its result is i32: end each way with a `return` (line 2, column 1)
function f(x     )      {
  if (x > 0) return x;
}
print_line(`${f(1)}`);
