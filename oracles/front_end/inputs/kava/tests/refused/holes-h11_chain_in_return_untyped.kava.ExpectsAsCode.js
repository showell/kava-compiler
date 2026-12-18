// refused: type: `R?.xs` is i64[], and `u` has no result type, so untyped code could change it: give it the result type `i64[]` (line 3, column 1)
const R                = { xs: [] };
function u() {
  return R?.xs;
}
u().length = 9;
print_line(`${R.xs.length}`);
