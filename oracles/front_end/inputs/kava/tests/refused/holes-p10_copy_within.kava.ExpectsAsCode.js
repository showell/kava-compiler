// refused: type: `copyWithin` on a i64[] isn't among the methods the type rules know: use `push`, `pop`, `includes`, `index_of`, `join`, `slice` or `filter`, or a loop (line 4, column 16)
function g()      {
  const xs        = [1, 2];
  xs.copyWithin(1, 0);
  const v      = xs[1];
  return v;
}
print_line(`${g()}`);
