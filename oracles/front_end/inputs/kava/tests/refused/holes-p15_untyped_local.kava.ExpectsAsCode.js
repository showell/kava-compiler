function g()      {
  let ys = [0];
  ys[3] = 1;
  const v      = ys[1];
  return v;
}
print_line(`${g()}`);
