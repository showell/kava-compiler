// refused: contracts: `positive`'s `requires 0 < n` isn't proved at this call (it passes `K` for `n`): here `n` is known only as any integer: add an `if` before the call, a `requires` to `shadowed`, or an `ensures` to what the value comes from (line 8, column 18)
const K      = 16;
function positive(n     )                     {
  return n;
}
function shadowed(xs       )      {
  const K      = xs[0];
  return positive(K);
}
print_line(`${positive(K)} ${shadowed([3])}`);
