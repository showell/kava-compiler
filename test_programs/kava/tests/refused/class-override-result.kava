// An override may not widen its parent's result: `a.get()` is proved an
// i32, and a `B` in `a` would give 2.5.
class A {
  get(): i32 {
    return 1;
  }
}
class B extends A {
  get(): number {
    return 2.5;
  }
}
function f(a: A): i32 {
  return a.get();
}
print_line(`${f(new B())}`);
