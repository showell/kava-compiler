// refused: type: `ys` is string[], and it meets `tmp` at `?:` with no type in common, so untyped code could change it: type `tmp` where it is declared: `let tmp: string[] = ...` (line 8, column 17)
// An inferred array untyped code has changed never joins a typed one, so
// the value they meet in is no string[]: a near miss of inferred-join.kava.
function bad(v) { v.push(5); }
function g(ys          , c         )         {
  const tmp = ["x", "y"];
  bad(tmp);
  const a = c ? ys : tmp;
  const out           = a;
  return out[2];
}
print_line(`${g(["a"], false)}`);
