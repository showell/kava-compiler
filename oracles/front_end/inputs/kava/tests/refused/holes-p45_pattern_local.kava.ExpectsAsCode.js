// refused: type: `a` is i64, and a pattern gives it a value with no known type: write `a` by itself, `a = ...`, where its value is held to its type, or bind the pattern's values to new names (line 4, column 4)
function g()      {
  let a      = 0;
  [a] = ["s"];
  return a;
}
print_line(`${g()}`);
