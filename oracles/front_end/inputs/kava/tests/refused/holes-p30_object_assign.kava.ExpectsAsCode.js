// refused: builtins: `Object.assign` writes properties by a call, past the rules that hold each write: write each property, `o.key = value` (line 4, column 9)
function g()      {
  const xs        = [];
  Object.assign(xs, { 3: 1 });
  const v      = xs[0];
  return v;
}
print_line(`${g()}`);
