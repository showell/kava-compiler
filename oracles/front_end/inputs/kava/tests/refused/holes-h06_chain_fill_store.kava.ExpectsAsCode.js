function g()      {
  const xs        = [1];
  xs?.fill(0)[7] = 1;
  return xs.length;
}
print_line(`${g()}`);
