const R                = { xs: [] };
function u(a = R.xs) {
  a.length = 9;
}
u();
print_line(`${R.xs.length}`);
