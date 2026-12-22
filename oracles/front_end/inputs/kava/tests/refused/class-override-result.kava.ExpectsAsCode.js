// An override may not widen its parent's result: `a.get()` is proved an
// i32, and a `B` in `a` would give 2.5.
class A {
  get()      {
    return 1;
  }
}
class B extends A {
  get()         {
    return 2.5;
  }
}
function f(a   )      {
  return a.get();
}
print_line(`${f(new B())}`);
