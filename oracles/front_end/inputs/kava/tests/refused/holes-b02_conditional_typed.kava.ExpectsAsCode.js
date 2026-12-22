function g(c         )      {
  const xs        = [];
  const ys        = [];
  (c ? xs : ys)[0] = "s";
  return xs.length;
}
print_line(`${g(true)}`);
