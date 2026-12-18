// refused: type: `B.put` is `put(x: i32): number`, and the method it overrides is `put(x: number): number`: a subclass's member keeps its parent's types (line 10, column 3)
// An override may not narrow its parent's parameter: a call through an `A`
// is checked against `A.put`'s `number`, and `B.put` would take 2.5 as an i32.
class A {
  put(x        )         {
    return x;
  }
}
class B extends A {
  put(x     )         {
    return x + 1;
  }
}
function f(a   )         {
  return a.put(2.5);
}
print_line(`${f(new B())}`);
