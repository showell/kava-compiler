// refused: the program without its additions is not in the JavaScript subset: unsupported: `delete` (line 4, column 3)
function g()      {
  const xs        = [1, 2];
  delete xs[0];
  const v      = xs[0];
  return v;
}
print_line(`${g()}`);
