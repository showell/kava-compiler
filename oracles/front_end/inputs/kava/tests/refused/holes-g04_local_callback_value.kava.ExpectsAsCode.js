// refused: type: `forEach`'s callback on a i64[] must be written in place, so its parameters can be held: write `.forEach((item) => ...)` (line 7, column 13)
function g()      {
  const xs        = [1];
  const cb = (v, i, arr) => {
    arr.length = 9;
  };
  xs.forEach(cb);
  return xs.length;
}
print_line(`${g()}`);
