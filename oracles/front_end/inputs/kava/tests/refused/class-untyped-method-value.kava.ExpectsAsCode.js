// A method of a typed class with no type of its own still has a typed
// `this`: taken as a value and called as `o.g()`, its `this` is `o`, whose
// `get` gives 2.5 where `x: i32` was proved.
class A {
  get()      {
    return 1;
  }
  h() {
    const x      = this.get();
    return x * 2;
  }
}
const a = new A();
const g = a.h;
const o = { get: () => 2.5, g: g };
print_line(`${o.g()}`);
