function g()      {
  const xs        = [];
  (0, xs)[3] = 1;
  return xs.length;
}
print_line(`${g()}`);
