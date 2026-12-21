// Products a loop makes once, before its head (x86/roc/LoopInvariants.roc,
// `products`), each pass making a new array the collector may take; and
// the shapes that keep their product in the loop or its test in place.
// `kept`'s `a * b + j` is made before the loop, its range tested on the
// read's cold way; with no pass, or a pass that never reaches the `*`, a
// product past 2^53 traps nowhere, as in checked mode.
function kept(cells           , x     , y     , n     )      {
  const a      = x % 1073741824;
  const b      = y % 1073741824;
  let count      = 0;
  for (let j      = 0; j < n; ++j) {
    const pair        = [j, j + 1];
    if (cells[a * b + j] && pair[1] > pair[0]) ++count;
  }
  return count;
}
function skipped(cells           , x     , y     , n     )      {
  const a      = x % 1073741824;
  const b      = y % 1073741824;
  let count      = 0;
  for (let j      = 0; j < n; ++j) {
    if (j < 0 && cells[a * b + j]) ++count;
  }
  return count;
}
// The product alone, not an index: its test stays at the `*`.
function alone(x     , y     , n     )      {
  const a      = x % 1073741824;
  const b      = y % 1073741824;
  let total      = 0;
  for (let j      = 0; j < n; ++j) {
    total = total + a * b;
  }
  return total;
}
// A factor the loop writes: the product is made at each pass.
function written(cells           , x     , y     , n     )      {
  let a      = x % 1073741824;
  const b      = y % 1073741824;
  let count      = 0;
  for (let j      = 0; j < n; ++j) {
    if (cells[a * b + j]) ++count;
    a = a % 2;
  }
  return count;
}
const cells            = [true, false, true, true, false, true, true];
print_line(`${kept(cells, 2, 2, 3)}`);
print_line(`${kept(cells, 1000000000, 10000000, 0)}`);
print_line(`${skipped(cells, 1000000000, 10000000, 5)}`);
print_line(`${alone(3, 4, 5)}`);
print_line(`${written(cells, 3, 1, 4)}`);
