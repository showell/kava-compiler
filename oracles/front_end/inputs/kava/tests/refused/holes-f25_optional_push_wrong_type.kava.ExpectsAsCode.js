// refused: type: `"s"` is string, and the i64[]'s item is i64: type the i64[]'s item as `string` (line 4, column 11)
function g()      {
  const xs        = [];
  xs?.push("s");
  const v      = xs[0];
  return v;
}
print_line(`${g()}`);
