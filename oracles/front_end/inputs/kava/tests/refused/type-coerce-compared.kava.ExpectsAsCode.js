function g(a) {
  return a;
}
function f(n: i64): boolean {
  const u = g(n);
  const v = g(n);
  const less = u < v;
  return true;
}
print_line(`${f(1)}`);
