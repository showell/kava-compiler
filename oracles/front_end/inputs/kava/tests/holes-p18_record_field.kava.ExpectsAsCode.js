function g()      {
  const r                = { xs: [] };
  r.xs[3] = 1;
  const v      = r.xs[0];
  return v;
}
print_line(`${g()}`);
