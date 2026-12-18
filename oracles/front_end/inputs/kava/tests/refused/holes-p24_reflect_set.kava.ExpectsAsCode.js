// refused: builtins: `Reflect` reaches every object's properties by a call, past the rules that hold each one: read and write each property by name (line 4, column 3)
function g()      {
  const xs        = [];
  Reflect.set(xs, 3, 1);
  const v      = xs[0];
  return v;
}
print_line(`${g()}`);
