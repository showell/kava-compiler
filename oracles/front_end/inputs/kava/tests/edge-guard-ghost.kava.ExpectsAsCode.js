// An untyped call of the typed `half` in a ghost statement, which a checked
// build keeps, stays guarded. kava once bound the names on a tree with
// every ghost statement blanked out, as strip mode deletes it, so the call
// had no binding and lost its guard. The near miss:
// edge-guard-ghost-shadow.kava.
function half(n     )      { return divTrunc(n, 2); }
function untyped() {
         
                                                        
   
  return 1;
}
console.log(half(8), untyped());
