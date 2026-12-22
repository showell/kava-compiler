// refused: type: `xs` is a template's slot, which converts it to text, but it is an array: write `.join(",")` of it, or the one item you mean (line 3, column 13)
function f(xs          )         {
  return `${xs}`;
}
print_line(`${f([1])}`);
