// An untyped function's parameter `half` is another variable than the
// typed `half`, so its call takes no guard (kava once guarded it by its
// spelling, and the checked run failed where node runs it).
function half(n     )      { return div_trunc(n, 2); }
function untyped(half) {
  return half("x");
}
print_untyped(half(8), untyped((s) => s + "?"));
function print_untyped(...values) {
  print_line(values.join(" "));
}
