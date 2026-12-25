// A near miss of edge-guard-shadow-local.kava: a plain untyped call of the
// typed `half`, with no shadow, stays guarded in checked mode.
function half(n: i32): i32 { return div_trunc(n, 2); }
function untyped() {
  return half(8);
}
print_untyped(untyped());
function print_untyped(...values) {
  print_line(values.join(" "));
}
