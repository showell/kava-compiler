// refused: type: `h` is a method of class `A`, whose `this` is typed: taken out as a value it could be called with any other `this`: call it on its instance (line 13, column 7)
// A pattern takes a method out of a typed class's instance as reading it
// does, so it is refused as `a.h` is: `h.call(o)` would run it with `o`.
class A {
  get()      {
    return 1;
  }
  h() {
    const x      = this.get();
    return x * 2;
  }
}
const { h } = new A();
print_line(`${h.call({ get: () => 2.5 })}`);
