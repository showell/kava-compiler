function sum(xs: i64[]): i64 cost linear(xs.length) {
  let s = 0;
  for (const x of xs) s += x;
  return s;
}
print_line(`${sum([1, 2])}`);
