function small(q: i64): i64 requires q <= 100 {
  return q;
}
function share(a: i64, b: i64): i64 requires 0 <= a && a <= 100 {
  return small(div_trunc(a, b));
}
print_line(`${share(50, 2)}`);
