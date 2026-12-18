// refused: the program without its additions is not in the JavaScript subset: unsupported: `arguments` (line 3, column 3)
function f(xs       )       {
  arguments[0][3] = 1;
}
function g()      {
  const xs        = [];
  f(xs);
  return xs.length;
}
print_line(`${g()}`);
