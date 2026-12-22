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
