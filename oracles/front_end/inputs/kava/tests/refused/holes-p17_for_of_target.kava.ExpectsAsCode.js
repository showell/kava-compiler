// refused: the program without its additions is not in the JavaScript subset: expected `;`, found `of` (line 4, column 14)
function g()      {
  const xs        = [];
  for (xs[3] of [1]) {}
  const v      = xs[0];
  return v;
}
print_line(`${g()}`);
