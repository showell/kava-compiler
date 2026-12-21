// refused: contracts: `gap`'s `ensures 0 <= result` isn't proved at a `return`: here `result` is known only as -4294967295..4294967295: add a `requires`, or an `if` before the `return` (line 2, column 35)
function gap(a     , b     )                          {
  return b - a;
}
print_line(`${gap(3, 7)}`);
