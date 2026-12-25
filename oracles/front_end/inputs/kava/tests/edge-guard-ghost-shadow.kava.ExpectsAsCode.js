// A near miss of edge-guard-ghost.kava: an untyped body's own `half`, a
// local, is another variable than the typed `half`, so the ghost's call of
// it takes no guard.
function half(n: i32): i32 { return div_trunc(n, 2); }
function untyped() {
  const half = (s) => s + "!";
         
                                                             
   
  return half("y");
}
print_untyped(half(8), untyped());
function print_untyped(...values) {
  print_line(values.join(" "));
}
