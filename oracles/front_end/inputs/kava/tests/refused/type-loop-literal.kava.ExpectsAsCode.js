function total()      {
  let t      = 0;
  for (const x of [1, 2, 3]) t = t + x;
  return t;
}
print_line(`${total()}`);
