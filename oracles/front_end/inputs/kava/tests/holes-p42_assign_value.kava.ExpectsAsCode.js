function g()      {
  const xs        = [];
  const k      = (xs[2] = 1);
  return k + xs.length;
}
print_line(`${g()}`);
