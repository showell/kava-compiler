// refused: builtins: `Object` isn't in kava: a record's fields are known by its type, so write each one, `o.key = value`, and a dictionary is a `Map` (line 4, column 3)
function g()      {
  const xs        = [];
  Object.assign(xs, { 3: 1 });
  const v      = xs[0];
  return v;
}
print_line(`${g()}`);
