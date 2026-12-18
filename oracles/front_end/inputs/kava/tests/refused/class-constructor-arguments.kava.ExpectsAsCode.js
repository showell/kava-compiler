// refused: type: `"x"` is string, and `C`'s parameter `n` is number: type `C`'s parameter `n` as `string` (line 8, column 15)
class C {
                
  constructor(n        ) {
    this.n = n;
  }
}
print_line(`${new C("x")}`);
