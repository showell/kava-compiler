// The near misses of the rule that no method of a typed class is taken as
// a value (KavaTyping's `instance_member`): a method called on its
// instance, through `this`, and in a function handed on that calls it.
class A {
  get()      {
    return 1;
  }
  h() {
    const x      = this.get();
    return x * 2;
  }
  twice() {
    return this.h() + this.h();
  }
}
function run(f) {
  return f();
}
const a = new A();
print_untyped(a.h(), a.twice(), run(() => a.h()), [1, 2].map(() => a.h()));
function print_untyped(...values) {
  print_line(values.join(" "));
}
