// refused: type: `R` is { xs: i64[] }, and the object it goes in has no type, so untyped code could change it: write it with a type: `const written: <its type> = ...` (line 4, column 18)
const R                = { xs: [] };
function u() {
  const o = { ...R };
  o.xs[3] = 1;
}
u();
print_line(`${R.xs.length}`);
