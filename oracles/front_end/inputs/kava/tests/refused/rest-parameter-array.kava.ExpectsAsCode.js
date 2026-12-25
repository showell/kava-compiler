// A rest parameter takes each argument as an item: `g(a)` makes `xs` the
// array `[a]`, so `xs[0]` is an array, not the i32 its type says. The fix,
// `g(a[0])`, passes the items one by one (a spread into typed parameters is
// refused).
function g(...xs: i32[]): i32 {
  return xs[0] * 2;
}
const a: i32[] = [3];
print_line(`${g(a)}`);
