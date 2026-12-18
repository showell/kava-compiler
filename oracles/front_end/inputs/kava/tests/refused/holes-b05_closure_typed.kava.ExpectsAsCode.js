// refused: type: `"s"` is string, and the i64[]'s item is i64: type the i64[]'s item as `string` (line 5, column 5)
function g()      {
  const xs        = [];
  const put = (k     )       => {
    xs[k] = "s";
  };
  put(0);
  return xs.length;
}
print_line(`${g()}`);
