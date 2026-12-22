const R                = { xs: [] };
function u(a) {
  a.length = 9;
}
function w() {
  u(R?.xs);
}
w();
print_line(`${R.xs.length}`);
