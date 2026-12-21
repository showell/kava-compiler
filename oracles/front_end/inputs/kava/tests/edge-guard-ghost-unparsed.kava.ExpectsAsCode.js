// A ghost the subset's parser refuses (its `==`), in a program with an
// edge guard, is read in every mode as before the size-and-ghost fix:
// strip and checked accept it, and its call of `half` stays unguarded, a
// known gap (KavaProgram.edge_callees_of). The fix once parsed the ghost
// for its bindings in every mode, so strip refused this program.
function half(n     )      { return div_trunc(n, 2); }
function u(x) {
                                
  return 1;
}
print_untyped(u(4));
function print_untyped(...values) {
  print_line(values.join(" "));
}
