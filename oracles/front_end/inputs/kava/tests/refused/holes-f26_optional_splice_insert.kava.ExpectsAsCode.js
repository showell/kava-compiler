function g()      {
  const xs        = [1];
  xs?.splice(5, 0, 7);
  xs?.copyWithin(4, 0);
  return xs.length;
}
print_line(`${g()}`);
