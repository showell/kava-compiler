// A single item taken apart is `undefined` past the array's end, so it has
// no type, though the rest beside it has: the near miss of
// rest-copied.kava.
function head(xs: i64[]): i64 {
  const [first, ...rest] = xs;
  return first + rest.length;
}
print_line(`${head([1, 2])}`);
