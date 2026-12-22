// A pattern takes a method out of a typed class's instance as reading it
// does, so it is refused as `a.h` is: `h.call(o)` would run it with `o`.
class A {
  get(): i32 {
    return 1;
  }
  h() {
    const x: i32 = this.get();
    return x * 2;
  }
}
const { h } = new A();
print_line(`${h.call({ get: () => 2.5 })}`);
