class C {
                 
}
function g(): i64 {
  const c: C = new C();
  c.xs[3] = 1;
  const v: i64 = c.xs[0];
  return v;
}
print_line(`${g()}`);
