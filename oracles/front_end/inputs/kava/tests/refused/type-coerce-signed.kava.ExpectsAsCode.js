// refused: type: `s` takes a sign, which converts it to a number, but it is a string: write `Number(s)` of it (line 3, column 13)
function f(s        )      {
  const z = +s;
  return 1;
}
print_line(`${f("1")}`);
