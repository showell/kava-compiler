function g()      {
  const xs        = [3, 1, 2];
  xs.sort((a     , b     )      => {
    xs[7] = 0;
    return a - b;
  });
  return xs.length;
}
print_line(`${g()}`);
