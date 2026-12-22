function sum(xs       )                             {
  let s = 0;
  for (const x of xs) s += x;
  return s;
}
print_line(`${sum([1, 2])}`);
