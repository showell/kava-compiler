// refused: type: `xs[k]` stores at `k`, which is no integer: an index is a whole number, and a store outside the array traps: type the index `i32` where it is declared, or convert it: `to_i32(...)` (line 5, column 3)
function g()      {
  const xs        = [1];
  const k         = "length";
  xs[k] = 4;
  const v      = xs[2];
  return v;
}
print_line(`${g()}`);
