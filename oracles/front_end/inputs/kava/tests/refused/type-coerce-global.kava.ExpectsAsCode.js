// refused: type: `xs` is a built-in's number, which it converts to one, but it is an array: name the item you mean, `xs[i]` (line 3, column 20)
function f(xs          )          {
  const z = is_nan(xs);
  return true;
}
print_line(`${f([1])}`);
