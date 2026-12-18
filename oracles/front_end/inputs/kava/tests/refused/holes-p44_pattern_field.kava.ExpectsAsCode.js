// refused: type: `r.a` is a place of a { a: i64 }, and a pattern can't hold what it writes to a type: write it by `r.a = <a value>` (line 4, column 4)
function g()      {
  const r             = { a: 0 };
  [r.a] = ["s"];
  const v      = r.a;
  return v;
}
print_line(`${g()}`);
