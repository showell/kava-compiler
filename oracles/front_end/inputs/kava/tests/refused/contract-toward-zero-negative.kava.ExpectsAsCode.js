// refused: contracts: `digit16`'s `requires 0 <= d && d < 16` isn't proved at this call (it passes `v % 16` for `d`): here `d` is known only as -15..15: add an `if` before the call, a `requires` to `digit_sum`, or an `ensures` to what the value comes from (line 9, column 19)
function digit16(d     )                                {
  return d;
}
function digit_sum(n     )      {
  let v      = n;
  let sum      = 0;
  while (v !== 0) {
    sum += digit16(v % 16);
    v = div_trunc(v, 16);
  }
  return sum;
}
print_line(`${digit_sum(-255)}`);
