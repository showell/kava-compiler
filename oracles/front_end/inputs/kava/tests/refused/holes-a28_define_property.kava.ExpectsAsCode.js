// refused: builtins: `Object` isn't in kava: a record's fields are known by its type, so write each one, `o.key = value`, and a dictionary is a `Map` (line 4, column 3)
function g()      {
  const xs        = [];
  Object.defineProperty(xs, "length", { value: 4 });
  return xs.length;
}
print_line(`${g()}`);
