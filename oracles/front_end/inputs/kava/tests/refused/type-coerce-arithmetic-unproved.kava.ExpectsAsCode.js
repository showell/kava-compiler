// refused: type: `u` and `v` are arithmetic's operands, but `u` and `v` have no proved type: annotate where each comes from with its type (line 8, column 15)
function g(a) {
  return a;
}
function f(n     )      {
  const u = g(n);
  const v = g(n);
  const w = u * v;
  return 1;
}
print_line(`${f(1)}`);
