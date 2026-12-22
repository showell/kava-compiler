// An inferred array untyped code has changed never fits a typed array's
// place, and `a` is a string[] from its declaration: a near miss of
// inferred-join.kava.
function bad(v) { v.push(5); }
function g(ys: string[]): string {
  const tmp = ["x", "y"];
  bad(tmp);
  let a = ys;
  a = tmp;
  const out: string[] = a;
  return out[2];
}
print_line(`${g(["a"])}`);
