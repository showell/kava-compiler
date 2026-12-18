// refused: a `cost` claim on `sum`, which has no `size` generator, isn't enforced yet, so a program can't use it (line 2, column 30)
function sum(xs       )                             {
  let s = 0;
  for (const x of xs) s += x;
  return s;
}
print_line(`${sum([1, 2])}`);
