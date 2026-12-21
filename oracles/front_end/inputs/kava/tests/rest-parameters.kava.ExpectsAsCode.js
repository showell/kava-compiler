// A typed rest parameter, `...xs: T[]`, is the array of every argument from
// its place on: each argument is held to its item's type, the body reads the
// array (KavaTyping's `filled_parameter`). Its near misses: no argument
// beside one or three, a typed parameter before it, i64 and number
// items, an override whose rest keeps its parent's type, and an untyped
// caller, whose checked build guards the arguments from the rest's place on.
function doubled(...xs       )      {
  return xs[0] * 2 + to_i32(xs.length);
}
print_line(`${doubled(3)} ${doubled(3, 4, 5)}`);

function counted(...xs       )      {
  return to_i32(xs.length);
}
print_line(`${counted()} ${counted(7)}`);

function after(n     , ...xs       )      {
  return n + to_i32(xs.length);
}
print_line(`${after(2)} ${after(2, 3, 4)}`);

function total(...xs       )      {
  let s      = 0;
  for (const x of xs) s += x;
  return s;
}
print_line(`${total(1, 2, 3)} ${total()} ${total(9007199254740991, -9007199254740991)}`);

function sum(...xs          )         {
  let s         = 0;
  for (const x of xs) s += x;
  return s;
}
print_line(`${sum(1.5, 2)} ${sum()}`);

class A {
  f(...xs       )      {
    return xs[0] * 2;
  }
}
class B extends A {
  f(...ys       )      {
    return ys[0] * 3;
  }
}
function k(a   )      {
  return a.f(3, 4);
}
print_line(`${k(new A())} ${k(new B())}`);

function untyped() {
  return doubled(5, 6);
}
print_untyped(untyped());
function print_untyped(...values) {
  print_line(values.join(" "));
}
