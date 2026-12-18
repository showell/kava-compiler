// refused: type: `c.n` is a place of a C, and a pattern can't hold what it writes to a type: write it by `c.n = <a value>` (line 7, column 4)
class C {
             
}
function g()      {
  const c    = new C();
  [c.n] = ["s"];
  return c.n + 1;
}
print_line(`${g()}`);
