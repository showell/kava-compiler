// refused: type: `xs["0"]` has no known type (it is an item read at `"0"`, which is string, not an integer), and `v` is i64: an index is a whole number, and a read outside the array traps: type the index `i32` where it is declared, or convert it: `to_i32(...)` (line 4, column 18)
function g()      {
  const xs        = [4];
  const v      = xs["0"];
  return v;
}
print_line(`${g()}`);
