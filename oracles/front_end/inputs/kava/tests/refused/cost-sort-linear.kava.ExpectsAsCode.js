// A sort under a linear claim: the static check prices it n log n.
function ranked(xs: i64[]): i64 cost linear(xs.length) {
  const out: i64[] = [...xs];
  out.sort((a, b) => a - b);
  let total: i64 = 0;
  for (const x of out) total += x;
  return total;
}

print_line(`${ranked([3, 1, 2])}`);
