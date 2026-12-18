// refused: type: `"s"` is string, and `put`'s parameter `k` is i64: type `put`'s parameter `k` as `string` (line 7, column 6)
function put(xs       , k     )       {
  xs[k] = 1;
}
function g()      {
  const xs        = [];
  put?.(xs, "s");
  return xs.length;
}
print_line(`${g()}`);
