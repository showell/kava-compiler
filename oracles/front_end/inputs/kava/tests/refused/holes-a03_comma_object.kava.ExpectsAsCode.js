// refused: the program without its additions is not in the JavaScript subset: unsupported: the comma operator (line 4, column 5)
function g()      {
  const xs        = [];
  (0, xs)[3] = 1;
  return xs.length;
}
print_line(`${g()}`);
