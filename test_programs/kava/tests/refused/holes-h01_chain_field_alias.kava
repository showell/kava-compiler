function g(): i64 {
  const r: { xs: i64[] } = { xs: [] };
  const a = r?.xs;
  a.length = 9;
  return r.xs.length;
}
print_line(`${g()}`);
