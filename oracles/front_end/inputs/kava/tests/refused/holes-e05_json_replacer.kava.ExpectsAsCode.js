// refused: type: `xs` is i64[], and `stringify` is a method of a value with no known type, so untyped code could change it: type that value as the type it holds, or keep `xs` from it (line 4, column 18)
function g()      {
  const xs        = [1, 2];
  JSON.stringify(xs, (k, v) => {
    if (k === "") v.length = 9;
    return v;
  });
  return xs.length;
}
print_line(`${g()}`);
