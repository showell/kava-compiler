// refused: type: `take` on a i64[] isn't among the methods the type rules know: use `push`, `pop`, `includes`, `index_of`, `join`, `slice` or `filter`, or a loop (line 4, column 25)
function g()      {
      const xs        = [];
  const v      = xs.take(5);
  return v;
}
print_line(`${g()}`);
