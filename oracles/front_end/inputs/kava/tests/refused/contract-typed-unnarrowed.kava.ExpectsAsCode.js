// refused: contracts: `first`'s `ensures 0 <= result` isn't proved at a `return`: here `result` is known only as any integer: add a `requires`, or an `if` before the `return` (line 2, column 32)
function first(xs       )                          {
  if (xs.length === 0) return 0;
  const x0      = xs[0];
  return x0;
}
print_line(`${first([5])}`);
