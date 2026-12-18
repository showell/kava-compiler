// refused: type: `r.a` is a place of a { a: i64 }, and a pattern can't hold what it writes to a type: write it by `r.a = <a value>` (line 4, column 9)
function g()      {
  const r             = { a: 0 };
  ({ b: r.a } = { b: "s" });
  return r.a;
}
print_line(`${g()}`);
