class C {
                 
}
function g()      {
  const c    = new C();
  c.xs[3] = 1;
  const v      = c.xs[0];
  return v;
}
print_line(`${g()}`);
