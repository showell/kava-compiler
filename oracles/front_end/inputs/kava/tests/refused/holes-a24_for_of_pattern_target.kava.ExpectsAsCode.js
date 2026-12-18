// refused: the program without its additions is not in the JavaScript subset: expected `;`, found `of` (line 5, column 16)
function g()      {
  const xs        = [];
  const rows          = [[1]];
  for ([xs[3]] of rows) {
  }
  return xs.length;
}
print_line(`${g()}`);
