// An override may not narrow its parent's parameter: a call through an `A`
// is checked against `A.put`'s `number`, and `B.put` would take 2.5 as an i32.
class A {
  put(x: number): number {
    return x;
  }
}
class B extends A {
  put(x: i32): number {
    return x + 1;
  }
}
function f(a: A): number {
  return a.put(2.5);
}
print_line(`${f(new B())}`);
