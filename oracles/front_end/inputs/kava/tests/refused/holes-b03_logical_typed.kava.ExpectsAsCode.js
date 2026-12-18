// refused: type: `"s"` is string, and the i64[]'s item is i64: type the i64[]'s item as `string` (line 5, column 3)
function g()      {
  const xs        = [];
  const ys        = [];
  (xs || ys)[0] = "s";
  (xs ?? ys)[0] = "s";
  return xs.length;
}
print_line(`${g()}`);
