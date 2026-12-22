const R                = { xs: [] };
function u(r = R) {
  r.xs[3] = 1;
  r.xs = [];
}
u();
print_line(`${R.xs.length}`);
