function g()      {
  const xs        = [1];
  xs["length"] = 4;
  const v      = xs[2];
  return v;
}
print_line(`${g()}`);
