// refused: arity: `an array's push` takes exactly 1 argument, and a spread passes any number: push one value a call, a loop for many (line 6, column 10)
function g()      {
  const u = [];
  u[2] = 1;
  const xs        = [];
  xs.push(...u);
  const v      = xs[0];
  return v + xs.length;
}
print_line(`${g()}`);
