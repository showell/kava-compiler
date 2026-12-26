// A sort costs n log n (kava/README.md's cost table), so a function that
// copies, sorts and walks once is linearithmic, as claimed. The cost runner
// must pass it.
function ranked(xs: i64[]): i64 cost linearithmic(xs.length) {
  const out: i64[] = [...xs];
  out.sort((a, b) => a - b);
  let total: i64 = 0;
  for (const x of out) total += x;
  return total;
}

print_line(`${ranked([3, 1, 2])}`);
