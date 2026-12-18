// refused: type: `xs` is a built-in's number, which it converts to one, but it is an array: name the item you mean, `xs[i]` (line 3, column 24)
function f(xs          )      {
  const z = Math.floor(xs);
  return 1;
}
print_line(`${f([1])}`);
