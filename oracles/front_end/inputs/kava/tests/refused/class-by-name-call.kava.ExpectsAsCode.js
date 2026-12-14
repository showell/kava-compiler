// refused: type: `o.add("x")`: `o` has no known type, and a typed class has a member `add`, which this call could reach: type `o` (line 9, column 8)
class C {
                
  add(k        )       {
    this.n += k;
  }
}
function f(o) {
  o.add("x");
}
f({ add: (k) => k });
