// refused: type: `"x"` is string, and `C`'s parameter `n` is number: type `C`'s parameter `n` as `string` (line 8, column 13)
class C {
                
  constructor(n        ) {
    this.n = n;
  }
}
console.log(new C("x"));
