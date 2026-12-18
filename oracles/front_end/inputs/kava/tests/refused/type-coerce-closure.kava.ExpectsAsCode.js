// refused: type: `xs` is joined to a string by `+`, which converts it to text, but it is an array: write `.join(",")` of it, or the one item you mean (line 4, column 26)
function f(xs            )       {
  const g = () => {
    print_line(`${"row " + xs}`);
  };
  g();
}
f([[1, 2], [3]]);
