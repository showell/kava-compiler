// refused: type: a function with a typed parameter is called only by its name, so it can't be taken as a value here: declare it by name and call it (line 4, column 11)
function g()      {
  const xs        = [3, 1, 2];
  xs.sort((a     , b     )      => {
    xs[7] = 0;
    return a - b;
  });
  return xs.length;
}
print_line(`${g()}`);
