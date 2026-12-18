// refused: type: `arr` would be the i64[] itself, which untyped code could change: name the array (line 4, column 13)
function g()      {
  const xs        = [1];
  xs.forEach(function (v, i, arr) {
    arr.length = 9;
  });
  return xs.length;
}
print_line(`${g()}`);
