// refused: `ys = xs` is an assignment inside an expression: write it as a statement of its own, then use what it sets (line 5, column 4)
function g()      {
  const xs        = [];
  let ys        = [];
  (ys = xs)[0] = "s";
  return xs.length;
}
print_line(`${g()}`);
