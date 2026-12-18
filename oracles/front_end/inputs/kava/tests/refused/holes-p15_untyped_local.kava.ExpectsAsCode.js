// refused: type: `ys[1]` has no known type (it is an item read of an array with no known type), and `v` is i64: type `ys` where it is declared, `const ys: i64[] = ...`, and loop `for (const item of ys)`, where each item has its type (line 5, column 18)
function g()      {
  let ys = [0];
  ys[3] = 1;
  const v      = ys[1];
  return v;
}
print_line(`${g()}`);
