// refused: type: a rest parameter would take the i64[] itself, which untyped code could change: name each parameter, and the array by its own name (line 4, column 14)
function g()      {
  const xs        = [1];
  xs.for_each((...args) => {
    args[2].length = 9;
  });
  return xs.length;
}
print_line(`${g()}`);
