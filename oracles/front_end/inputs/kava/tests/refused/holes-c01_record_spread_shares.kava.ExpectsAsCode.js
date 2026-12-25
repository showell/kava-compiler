const R: { xs: i64[] } = { xs: [] };
function u() {
  const o = { ...R };
  o.xs[3] = 1;
}
u();
print_line(`${R.xs.length}`);
