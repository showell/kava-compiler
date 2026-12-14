// A near miss of edge-guard-ghost.kava: an untyped body's own `half`, a
// local, is another variable than the typed `half`, so the ghost's call of
// it takes no guard.
function half(n     )      { return divTrunc(n, 2); }
function untyped() {
  const half = (s) => s + "!";
         
                                                             
   
  return half("y");
}
console.log(half(8), untyped());
