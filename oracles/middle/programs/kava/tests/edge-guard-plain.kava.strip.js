// A near miss of edge-guard-shadow-local.kava: a plain untyped call of the
// typed `half`, with no shadow, stays guarded in checked mode.
function half(n) { return Math.trunc((n) / ( 2)); }
function untyped() {
  return half(8);
}
print_untyped(untyped());
function print_untyped(...values) {
  console.log(values.join(" "));
}
