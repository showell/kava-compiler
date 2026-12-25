// An untyped call of the typed `half` in a ghost statement, which a checked
// build keeps, stays guarded. kava once bound the names on a tree with
// every ghost statement blanked out, as strip mode deletes it, so the call
// had no binding and lost its guard. The near miss:
// edge-guard-ghost-shadow.kava.
function half(n: i32): i32 { return div_trunc(n, 2); }
function untyped() {
         
                                                        
   
  return 1;
}
print_untyped(half(8), untyped());
function print_untyped(...values) {
  print_line(values.join(" "));
}
