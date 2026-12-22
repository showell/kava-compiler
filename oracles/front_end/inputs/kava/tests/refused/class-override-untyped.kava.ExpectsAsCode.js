// An untyped override of a typed method: its result is proved nothing, and
// `a.get()` of an `A` is proved an i32.
class A {
  get()      {
    return 1;
  }
}
class B extends A {
  get() {
    return 2.5;
  }
}
function f(a   )      {
  return a.get();
}
print_line(`${f(new B())}`);
