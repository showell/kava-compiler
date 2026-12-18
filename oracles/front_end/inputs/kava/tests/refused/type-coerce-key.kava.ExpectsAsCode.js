// refused: type: `xs` is a computed key, which converts it to a string, but it is number[]: key by a string or an integer (line 3, column 15)
function f(xs          , ys          )      {
  const z = ys[xs];
  return 1;
}
print_line(`${f([0], [1])}`);
