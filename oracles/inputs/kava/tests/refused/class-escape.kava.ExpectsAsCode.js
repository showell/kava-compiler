// refused: type: `C()` is C, and `keep`'s parameters have no type, so untyped code could change it: type that parameter as `C` (line 8, column 10)
class C {
                
}
function keep(v) {
  return 1;
}
keep(new C());
