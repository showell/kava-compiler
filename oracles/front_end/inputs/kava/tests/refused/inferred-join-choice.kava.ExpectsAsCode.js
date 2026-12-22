// An inferred array untyped code has changed never joins a typed one, so
// the value they meet in is no string[]: a near miss of inferred-join.kava.
function bad(v) { v.push(5); }
function g(ys          )         {
  const tmp = ["x", "y"];
  bad(tmp);
  const out           = ys.length > 5 ? ys : tmp;
  return out.join("|");
}
print_line(`${g(["a"])}`);
