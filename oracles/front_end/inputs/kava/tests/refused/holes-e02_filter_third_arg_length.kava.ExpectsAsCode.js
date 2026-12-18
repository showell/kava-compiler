// refused: type: `arr` would be the i64[] itself, which untyped code could change: name the array (line 4, column 30)
function g()      {
  const xs        = [1, 2];
  const ys        = xs.filter((v, i, arr) => {
    arr.length = 9;
    return true;
  });
  return xs.length + ys.length;
}
print_line(`${g()}`);
