// refused: type: `tmp` is an array written with no type, which untyped code may change, and `a` is string[], the type its declaration at line 9 gave it: write the value to a local of its own (line 10, column 7)
// An inferred array untyped code has changed never fits a typed array's
// place, and `a` is a string[] from its declaration: a near miss of
// inferred-join.kava.
function bad(v) { v.push(5); }
function g(ys          )         {
  const tmp = ["x", "y"];
  bad(tmp);
  let a = ys;
  a = tmp;
  const out           = a;
  return out[2];
}
print_line(`${g(["a"])}`);
