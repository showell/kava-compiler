// The near misses of the override rule (KavaTyping's `overrides_checked`):
// an override with its parent's exact types, its parameter named anew, a
// field redeclared with its parent's type, and untyped classes, which keep
// JavaScript's freedom. Each call through the parent's type reaches the
// child's code.
class A {
             
  get(): i32 {
    return this.n;
  }
  scaled(by: i64): i64 {
    return by * 2;
  }
}
class B extends A {
             
  get(): i32 {
    return this.n + 1;
  }
  scaled(factor: i64): i64 {
    return factor * 3;
  }
}
function f(a: A): i64 {
  return to_i64(a.get()) + a.scaled(5);
}
print_line(`${f(new A())} ${f(new B())}`);

class Plain {
  say() {
    return "plain";
  }
}
class Loud extends Plain {
  say() {
    return 2.5;
  }
}
print_untyped(new Plain().say(), new Loud().say());
function print_untyped(...values) {
  print_line(values.join(" "));
}
