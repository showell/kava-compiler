const R                = { xs: [] };
function u() {
  return R?.xs;
}
u().length = 9;
print_line(`${R.xs.length}`);
