// refused: type: `u` and `v` are compared, but `u` and `v` have no proved type: annotate where each comes from with its type (line 8, column 18)
function g(a) {
  return a;
}
function f(n     )          {
  const u = g(n);
  const v = g(n);
  const less = u < v;
  return true;
}
print_line(`${f(1)}`);
