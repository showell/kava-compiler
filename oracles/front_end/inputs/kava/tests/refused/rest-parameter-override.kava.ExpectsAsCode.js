// refused: type: `B.f` is `f(...xs: i32[]): i32`, and the method it overrides is `f(xs: i32[]): i32`: a subclass's member keeps its parent's types (line 10, column 3)
// A rest parameter can't stand in for an array parameter: a call through
// an `A` passes the array itself, which `B.f` would take as its first item.
class A {
  f(xs       )      {
    return xs[0] * 2;
  }
}
class B extends A {
  f(...xs       )      {
    return xs[0] * 2;
  }
}
function k(a   )      {
  const xs        = [3];
  return a.f(xs);
}
print_line(`${k(new A())} ${k(new B())}`);
