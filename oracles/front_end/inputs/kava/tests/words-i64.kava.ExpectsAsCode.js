// An `i64[]` laid out as 64-bit integers by js-x86 (ItemLayouts' `Words64`,
// x86/ARRAY_LAYOUTS.md's slice W1a): made by literals and by pushes past
// its first room (4) and its doublings, read and written at an index and at
// its length, its `length` after each, passed to a function and returned,
// holding negatives and the ends of an i64's range, ±(2^53 - 1). Its items
// are printed one by one (printing an array whole is slice W2). Every array
// stays in functions' locals, so the program lays them out.
function grown(n     )        {
  const items        = [];
  for (let i      = 0; i < n; ++i) items.push(i * i - 3);
  return items;
}
function total(items       )      {
  let sum      = 0;
  const n      = items.length;
  for (let i      = 0; i < n; ++i) sum = sum + items[i];
  return sum;
}
function main()       {
  const empty        = [];
  print_line(`${empty.length} ${total(empty)}`);
  const few        = [9007199254740991, -9007199254740991, 0, -1];
  print_line(`${few.length} ${few[0]} ${few[1]} ${few[2]} ${few[3]}`);
  few[2] = 42;
  few[few.length] = -7;
  print_line(`${few.length} ${few[2]} ${few[4]} ${few[0] + few[1]}`);
  const sizes        = [3, 4, 5, 8, 9, 33];
  let k      = 0;
  while (k < sizes.length) {
    const n      = sizes[k];
    const g        = grown(n);
    print_line(`${n} ${g.length} ${total(g)} ${g[n - 1]} ${g.push(n)} ${g.length} ${g[n]}`);
    k = k + 1;
  }
}
main();
