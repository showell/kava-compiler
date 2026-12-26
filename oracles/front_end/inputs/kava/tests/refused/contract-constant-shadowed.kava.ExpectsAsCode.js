const K: i64 = 16;
function positive(n: i64): i64 requires 0 < n {
  return n;
}
function shadowed(xs: i64[]): i64 {
  const K: i64 = xs[0];
  return positive(K);
}
print_line(`${positive(K)} ${shadowed([3])}`);
