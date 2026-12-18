// refused: the program without its additions is not in the JavaScript subset: unsupported: holes in an array (`,,`), or a missing item (line 3, column 25)
function g()      {
  const xs        = [1, , 3];
  const v      = xs[1];
  return v;
}
print_line(`${g()}`);
