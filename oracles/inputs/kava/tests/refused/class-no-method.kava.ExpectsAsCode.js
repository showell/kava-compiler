// refused: type: `c.nope()`: class `C` has no method `nope`: declare it among its members (line 9, column 1)
class C {
                
  add(k        )       {
    this.n += k;
  }
}
const c    = new C();
c.nope();
