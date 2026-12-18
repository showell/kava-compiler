// A near miss of edge-guard-shadow-local.kava: an inner block declares its
// own `half`, but the call after the block is the typed `half`'s, so it
// stays guarded in checked mode.
function half(n) { return Math.trunc((n) / ( 2)); }
function untyped() {
  {
    const half = (s) => s + "!";
    console.log(`${half("x")}`);
  }
  return half(8);
}
print_untyped(untyped());
function print_untyped(...values) {
  console.log(values.join(" "));
}
