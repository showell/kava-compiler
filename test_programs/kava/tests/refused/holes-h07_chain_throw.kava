const R: { xs: i64[] } = { xs: [] };
function w() {
  try {
    throw R?.xs;
  } catch (e) {
    e.length = 9;
  }
}
w();
print_line(`${R.xs.length}`);
