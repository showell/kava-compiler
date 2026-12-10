// refused: type: `xs` is i64[], and `set` is a method of a value with no known type, so untyped code could change it: type that value as the type it holds, or keep `xs` from it (line 4, column 15)
function g()      {
  const xs        = [];
  Reflect.set(xs, 3, 1);
  const v      = xs[0];
  return v;
}
console.log(g());
