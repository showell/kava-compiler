function sum(xs: i64[]): i64                        {
  let s = 0;
  for (const x of xs) s += x;
  return s;
}
print_line(`${sum([1, 2])}`);
