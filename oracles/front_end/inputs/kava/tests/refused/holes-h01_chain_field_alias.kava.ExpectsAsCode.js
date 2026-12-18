// refused: type: a i64[]'s `length` isn't written: its items would no longer be its type: make a new array: `xs.slice(0, n)` (line 5, column 3)
function g()      {
  const r                = { xs: [] };
  const a = r?.xs;
  a.length = 9;
  return r.xs.length;
}
print_line(`${g()}`);
