// refused: contracts: `positive`'s `ensures result > 0` isn't proved at a `return`: here `result` is known only as 0..2147483647: add a `requires`, or an `if` before the `return` (line 2, column 32)
function positive(x     )                         {
  if (x < 0) return -x;
  return x;
}
print_line(`${positive(3)}`);
