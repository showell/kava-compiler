// refused: the program without its additions is not in the JavaScript subset: SyntaxError: Invalid left-hand side in assignment (line 4, column 3)
function g()      {
  const xs        = [1];
  xs?.fill(0)[7] = 1;
  return xs.length;
}
print_line(`${g()}`);
