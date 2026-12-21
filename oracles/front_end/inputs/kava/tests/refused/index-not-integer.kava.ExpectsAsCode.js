// refused: type: `xs[k]` reads at `k`, which is number, no integer: an index is a whole number, and a read outside the string or array traps: type the index `i32` where it is declared, or convert it: `to_i32(...)` (line 4, column 12)
// An index read's index is an integer: a number may hold a fraction.
function pick(xs          , k        )         {
  return xs[k];
}
print_line(`${pick([1, 2], 1)}`);
