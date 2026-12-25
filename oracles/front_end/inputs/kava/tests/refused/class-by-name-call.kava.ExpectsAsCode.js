class C {
                
  add(k: number): void {
    this.n += k;
  }
}
function f(o) {
  o.add("x");
}
f({ add: (k) => k });
