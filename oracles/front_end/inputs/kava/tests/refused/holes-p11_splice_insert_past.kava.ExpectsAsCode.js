// refused: arity: `an array's splice` takes exactly 2 arguments, and is given 3: pass the start and the count to remove; insert into a new array (line 4, column 12)
function g()      {
  const xs        = [1];
  xs.splice(5, 0, 7);
  const v      = xs[1];
  return v;
}
print_line(`${g()}`);
