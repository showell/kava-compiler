class C {
                
  add(k        )       {
    this.n += k;
  }
}
function f(o) {
  o.add("x");
}
f({ add: (k) => k });
