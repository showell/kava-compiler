// refused: type: `"x"` is string, and `C.add`'s parameter `k` is number: type `C.add`'s parameter `k` as `string` (line 9, column 6)
class C {
                
  add(k        )       {
    this.n += k;
  }
}
const c    = new C();
c.add("x");
