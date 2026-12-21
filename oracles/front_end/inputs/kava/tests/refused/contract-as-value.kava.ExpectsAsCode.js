// refused: contracts: `half` has a `requires`, so it is only called by name, where each call proves it: call it directly (line 5, column 11)
function half(x)                 {
  return x;
}
const f = half;
print_line(`${f(4)}`);
