const R: { xs: i64[] } = { xs: [] };
function w() {
  let a;
  [a = R?.xs] = [];
  a.length = 9;
}
w();
print_line(`${R.xs.length}`);
