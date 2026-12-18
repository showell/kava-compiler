// refused: type: `"x"` is string, and `this.n` is number: type `this.n` as `string` (line 5, column 5)
class C {
                
  set() {
    this.n = "x";
  }
}
print_line(`${new C()}`);
