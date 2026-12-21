// refused: type: `arr` would be the i64[] itself, which untyped code could change: name the array (line 4, column 14)
function g()      {
  const xs        = [1, 2];
  xs.for_each((v, i, arr) => {
    arr[9] = 1;
  });
  return xs.length;
}
print_line(`${g()}`);
