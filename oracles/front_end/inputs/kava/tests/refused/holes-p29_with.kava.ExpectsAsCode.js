// refused: type: `with` on a i64[] isn't among the methods the type rules know: use `push`, `pop`, `includes`, `index_of`, `join`, `slice` or `filter`, or a loop (line 4, column 28)
function g()      {
  const xs        = [1];
  const ys        = xs.with(0, 2);
  const v      = ys[0];
  return v;
}
print_line(`${g()}`);
