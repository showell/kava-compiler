// refused: type: `xs` is converted, but it is an array: write `.join(",")` of it, or the one item you mean (line 3, column 17)
function f(xs          )         {
  return String(xs);
}
print_line(`${f([1])}`);
