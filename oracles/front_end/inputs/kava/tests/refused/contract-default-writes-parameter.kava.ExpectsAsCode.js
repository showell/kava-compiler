function q(x: i64): i64                 {
  return x % 4;
}
function m(n: i64, g = (n = -1)): i64                 {
  return q(n);
}
print_line(`${m(6)}`);
