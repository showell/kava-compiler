// refused: type: `R?.xs` is i64[], and the array it goes in has no type, so untyped code could change it: write it with a type: `const written: <its type> = ...` (line 4, column 9)
const R                = { xs: [] };
function u() {
  const box = [R?.xs];
  box[0].length = 9;
}
u();
print_line(`${R.xs.length}`);
