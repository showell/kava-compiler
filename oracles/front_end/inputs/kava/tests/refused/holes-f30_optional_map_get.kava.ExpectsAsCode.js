// refused: type: `"s"` is string, and the Map<string, i64[]>'s value is i64[]: type the Map<string, i64[]>'s value as `string` (line 4, column 9)
function g()      {
  const m                     = new Map();
  m?.set("a", "s");
  return 0;
}
print_line(`${g()}`);
