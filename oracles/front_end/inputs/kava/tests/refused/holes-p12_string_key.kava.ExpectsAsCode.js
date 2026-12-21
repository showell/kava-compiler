// refused: type: `xs["3"]` stores at `"3"`, which is no integer: an index is a whole number, and a store outside the array traps: type the index `i32` where it is declared, or convert it: `to_i32(...)` (line 4, column 3)
function g()      {
  const xs        = [];
  xs["3"] = 1;
  const v      = xs[0];
  return v;
}
print_line(`${g()}`);
