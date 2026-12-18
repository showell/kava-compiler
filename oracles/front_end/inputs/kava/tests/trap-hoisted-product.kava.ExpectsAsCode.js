// A product its loop makes before its head (x86/roc/LoopInvariants.roc,
// `products`) whose range test moves to the read's cold way still traps
// with the product's message, at the first pass that reaches it, after
// what the program printed before: a loop with no pass and a product in
// range print first. The loop holds no call, so its plan holds.
function kept(cells           , x     , y     , n     )      {
  const a      = x % 1073741824;
  const b      = y % 1073741824;
  let count      = 0;
  for (let j      = 0; j < n; j++) {
    if (cells[a * b + j]) count++;
  }
  return count;
}
const cells            = [true, false, true, true, false, true, true];
print_line(`${kept(cells, 1000000000, 10000000, 0)}`);
print_line(`${kept(cells, 2, 1, 2)}`);
print_line(`${kept(cells, 1000000000, 10000000, 2)}`);
