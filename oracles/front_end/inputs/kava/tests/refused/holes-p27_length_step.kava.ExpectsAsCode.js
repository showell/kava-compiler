// refused: type: a i64[]'s `length` isn't written: its items would no longer be its type: make a new array: `xs.slice(0, n)` (line 4, column 3)
function g()      {
  const xs        = [1];
  xs.length++;
  const v      = xs[1];
  return v;
}
print_line(`${g()}`);
