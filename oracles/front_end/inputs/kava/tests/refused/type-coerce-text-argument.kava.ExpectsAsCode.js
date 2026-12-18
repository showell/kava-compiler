// refused: type: `xs` is a built-in's text, a string, but it is number[]: pass a string (line 3, column 25)
function f(xs          )          {
  return "abc".includes(xs);
}
print_line(`${f([1])}`);
