function g()      {
  const r                = { xs: [] };
  const a = r?.xs;
  a.length = 9;
  return r.xs.length;
}
print_line(`${g()}`);
