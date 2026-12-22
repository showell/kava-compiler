const R                = { xs: [] };
function u() {
  const box = [R?.xs];
  box[0].length = 9;
}
u();
print_line(`${R.xs.length}`);
