const K      = 16;
function positive(n     )                     {
  return n;
}
function shadowed(xs       )      {
  const K      = xs[0];
  return positive(K);
}
print_line(`${positive(K)} ${shadowed([3])}`);
