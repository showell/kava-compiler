// refused: type: `for_each`'s callback on a i64[] must be written in place, so its parameters can be held: write `.for_each((item) => ...)` (line 7, column 14)
function u(v, i, arr) {
  arr.length = 9;
}
function g()      {
  const xs        = [1];
  xs.for_each(u);
  return xs.length;
}
print_line(`${g()}`);
