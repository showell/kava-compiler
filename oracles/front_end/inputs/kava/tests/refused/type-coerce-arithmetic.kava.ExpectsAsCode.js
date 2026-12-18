// refused: type: `b * 2` multiplies boolean and number, and a boolean is no number: write `(b ? 1 : 0)` (line 3, column 13)
function f(xs          , b         )      {
  const z = b * 2;
  return 1;
}
print_line(`${f([1], true)}`);
