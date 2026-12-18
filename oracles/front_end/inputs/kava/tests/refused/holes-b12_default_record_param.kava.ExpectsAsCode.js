// refused: defaults: `u`'s parameter `r` has a default value, but a function takes exactly the parameters it declares: drop the default and pass the value at the call (line 3, column 12)
const R                = { xs: [] };
function u(r = R) {
  r.xs[3] = 1;
  r.xs = [];
}
u();
print_line(`${R.xs.length}`);
