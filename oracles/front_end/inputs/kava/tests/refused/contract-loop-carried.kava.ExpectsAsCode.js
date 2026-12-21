// refused: contracts: `digit`'s `requires n < 10` isn't proved at this call (it passes `i` for `n`): here `n` is known only as 0..2147483646: add an `if` before the call, a `requires` to `digits`, or an `ensures` to what the value comes from (line 8, column 10)
function digit(n     )                      {
  return n;
}
function digits(k     )      {
  let i      = 0;
  while (i < k) {
    digit(i);
    i++;
  }
  return i;
}
print_line(`${digits(5)}`);
