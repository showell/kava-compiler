// An inferred array untyped code has changed never joins a typed one, so
// the value they meet in is no string[]: a near miss of inferred-join.kava.
function bad(v) { v.push(5); }
function g(ys: string[]): string {
  const tmp = ["x", "y"];
  bad(tmp);
  let a = tmp;
  a = ys;
  a = tmp;
  const out: string[] = a;
  return out[2];
}
print_line(`${g(["a"])}`);
