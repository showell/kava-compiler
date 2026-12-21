// refused: type: `xs[true]` stores at `true`, which is no integer: an index is a whole number, and a store outside the array traps: type the index `i32` where it is declared, or convert it: `to_i32(...)` (line 4, column 3)
function g()      {
  const xs        = [];
  xs[true] = 1;
  return xs.length;
}
print_line(`${g()}`);
