const R                = { xs: [] };
function u() {
  const o = { ...R };
  o.xs[3] = 1;
}
u();
print_line(`${R.xs.length}`);
